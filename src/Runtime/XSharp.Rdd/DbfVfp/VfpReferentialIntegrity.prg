//
// Copyright (c) B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.RDD.Enums
USING XSharp.RDD.CDX
USING XSharp.RDD.Support
USING System.IO
USING System.Collections.Generic
USING System.Diagnostics
USING System.Linq
USING STATIC XSharp.Conversions

BEGIN NAMESPACE XSharp.RDD
PARTIAL CLASS DBFVFP
    PRIVATE _restrictInsert AS DbcRelation[]
    PRIVATE _riWriteScope AS VfpRiScope
    INTERNAL PROPERTY IsRiLookup AS LOGIC AUTO
    PRIVATE _riUpdates AS KeyValuePair<DbcRelation,DbcTable>[]
    PRIVATE _riDeletes AS KeyValuePair<DbcRelation,DbcTable>[]
    PRIVATE CONST RiUpdate := 0 AS INT
    PRIVATE CONST RiDelete := 1 AS INT
    PRIVATE CONST RiInsert := 2 AS INT
    PRIVATE _riInsertTrigger AS VfpRiTrigger
    PRIVATE _riUpdateTrigger AS VfpRiTrigger
    PRIVATE _riDeleteTrigger AS VfpRiTrigger

    PRIVATE METHOD LoadRiRules(table AS DbcTable) AS VOID
        SELF:_riUpdateTrigger := RiTrigger(table, DatabasePropertyType.UpdateTrigger, "update")
        SELF:_riDeleteTrigger := RiTrigger(table, DatabasePropertyType.DeleteTrigger, "delete")
        SELF:_riInsertTrigger := RiTrigger(table, DatabasePropertyType.InsertTrigger, "insert")
        IF SELF:_riInsertTrigger != VfpRiTrigger.Missing .OR. SELF:_riUpdateTrigger != VfpRiTrigger.Missing
            VAR rules := table:Relations:Where({ relation => RiAction(relation, RiInsert) != VfpRiAction.Ignore }):ToArray()
            IF rules:Length != 0
                SELF:_restrictInsert := rules
            ENDIF
        ENDIF
        IF SELF:_riUpdateTrigger != VfpRiTrigger.Missing
            SELF:_riUpdates := FindIncomingRules(table, RiUpdate, OUT SELF:_cascadeUpdate)
        ENDIF
        IF SELF:_riDeleteTrigger != VfpRiTrigger.Missing
            SELF:_riDeletes := FindIncomingRules(table, RiDelete, OUT SELF:_cascadeDelete)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD FindIncomingRules(table AS DbcTable, position AS INT, cascade OUT LOGIC) AS KeyValuePair<DbcRelation,DbcTable>[]
        VAR rules := List<KeyValuePair<DbcRelation,DbcTable>>{}
        cascade := FALSE
        FOREACH VAR child IN table:Database:Tables
            child:GetData()
            FOREACH VAR relation IN child:Relations
                IF String.Equals(relation:ParentTable, table:ObjectName, StringComparison.OrdinalIgnoreCase)
                    VAR action := RiAction(relation, position)
                    IF action != VfpRiAction.Ignore
                        rules:Add(KeyValuePair<DbcRelation,DbcTable>{relation, child})
                        IF action == VfpRiAction.Cascade .OR. child == table
                            cascade := TRUE
                        ENDIF
                    ENDIF
                ENDIF
            NEXT
        NEXT
        RETURN IIF(rules:Count == 0, NULL, rules:ToArray())

    OVERRIDE METHOD Delete() AS LOGIC
        IF SELF:_edits != NULL
            RETURN SELF:BufferChange(0, TRUE)
        ENDIF
        IF SELF:_cascade == NULL .AND. SELF:_cascadeDelete
            RETURN SELF:RunCascade({ => SELF:DeleteCore() })
        ENDIF
        RETURN SELF:DeleteCore()

    PRIVATE METHOD DeleteCore() AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:_riDeletes != NULL
            IF !SELF:_CheckReadOnlyWrite()
                RETURN FALSE
            ENDIF
            SELF:ForceRel()
            TRY
                IF SELF:_readRecord() .AND. SELF:_isValid .AND. !SELF:_Deleted
                    IF SELF:_cascade != NULL
                        SELF:_cascade:Collect(SELF, SELF:_RecordBuffer, NULL)
                    ELSE
                        SELF:ValidateParentRestriction(SELF:_riDeletes, FALSE)
                    ENDIF
                ENDIF
            CATCH ex AS Exception
                SELF:_ReportVfpWriteError(ex, "DBFVFP.Delete")
                RETURN FALSE
            END TRY
        ENDIF
        RETURN SUPER:Delete()

    PRIVATE METHOD ValidateParentRestriction(rules AS KeyValuePair<DbcRelation,DbcTable>[], editing AS LOGIC) AS VOID
        IF rules == NULL
            RETURN
        ENDIF
        VAR checks := List<VfpRiCheck>{}
        SELF:CollectParentRiChecks(rules, SELF:_RecordBuffer, SELF:_ruleBuffer, checks, editing)
        FOREACH VAR check IN checks
            IF SELF:HasRiMatch(check:Table, check:TargetTag, check:FieldType, check:Value, FALSE)
                SELF:RejectRiParent(editing)
            ENDIF
        NEXT
        RETURN

    PRIVATE METHOD CheckChildPolicy(relation AS DbcRelation, editing AS LOGIC) AS LOGIC
        RETURN CheckRiAction(SELF:oDbcTable, relation, RiInsert, IIF(editing, "Child Update", "Child Insert"), ;
            IIF(editing, SELF:_riUpdateTrigger, SELF:_riInsertTrigger)) != VfpRiAction.Ignore

    PRIVATE METHOD ValidateRestrictInsert(editing AS LOGIC) AS VOID
        IF SELF:_restrictInsert == NULL .OR. IIF(editing, SELF:_riUpdateTrigger, SELF:_riInsertTrigger) == VfpRiTrigger.Missing
            RETURN
        ENDIF
        FOREACH VAR relation IN SELF:_restrictInsert
            IF !SELF:CheckChildPolicy(relation, editing)
                LOOP
            ENDIF
            VAR childTag := SELF:RequireRiTag(relation:ChildTag)
            VAR fieldType := SELF:RiType(childTag)
            VAR value := SELF:ReadRiValue(childTag, SELF:_ruleBuffer)
            IF editing
                VAR oldValue := SELF:ReadRiValue(childTag, SELF:_RecordBuffer)
                IF Object.Equals(value, oldValue)
                    LOOP
                ENDIF
            ENDIF
            IF value == NULL .OR. value == DBNull.Value .OR. !SELF:HasRiParent(relation, fieldType, value)
                SELF:RejectRiChild()
            ENDIF
        NEXT
        RETURN

    INTERNAL METHOD RequireRiTag(name AS STRING) AS CdxTag
        VAR tag := SELF:StructuralRiBag():Tags:FirstOrDefault({ item => String.Equals(item:OrderName, name, StringComparison.OrdinalIgnoreCase) })
        IF tag != NULL
            RETURN tag
        ENDIF
        THROW Error{"Missing structural tag for referential integrity: " + name}

    PRIVATE METHOD RiType(tag AS CdxTag) AS DbFieldType
        IF tag:IsConditional .OR. (!tag:Candidate .AND. tag:Unique)
            THROW Error{"Incompatible referential integrity tag: " + tag:OrderName}
        ENDIF
        IF tag:RiField > 0
            VAR column := (DbfColumn)SELF:_GetColumn(tag:RiField)
            IF !column:IsMemo
                RETURN column:FieldType
            ENDIF
        ELSE
            SWITCH tag:KeyType
            CASE __UsualType.String
                RETURN DbFieldType.Character
            CASE __UsualType.Long
                RETURN DbFieldType.Integer
            CASE __UsualType.Date
                RETURN DbFieldType.Date
            CASE __UsualType.Float
            CASE __UsualType.Real8
                RETURN DbFieldType.Number
            END SWITCH
        ENDIF
        THROW Error{"Unsupported referential integrity key: " + tag:Expression}

    PRIVATE METHOD HasRiParent(relation AS DbcRelation, fieldType AS DbFieldType, value AS OBJECT) AS LOGIC
        VAR database := SELF:oDbcTable:Database
        VAR parent := IIF(String.IsNullOrWhiteSpace(relation:ParentTable), NULL, database:FindTable(relation:ParentTable))
        IF parent == SELF:oDbcTable
            VAR tag := SELF:RequireRiTag(relation:ParentTag)
            IF tag:Candidate .AND. SELF:RiType(tag) == fieldType .AND. SameRiValue(value, SELF:ReadRiValue(tag, SELF:_ruleBuffer))
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN SELF:HasRiMatch(parent, relation:ParentTag, fieldType, value, TRUE)

    PRIVATE METHOD HasRiMatch(table AS DbcTable, tagName AS STRING, sourceType AS DbFieldType, value AS OBJECT, requireCandidate AS LOGIC) AS LOGIC
        SELF:RequireRiTable(table)
        IF SELF:_riWriteScope != NULL
            RETURN SELF:_riWriteScope:Resolve(table):ProbeRiKey(tagName, sourceType, value, requireCandidate, TRUE)
        ENDIF
        VAR areas := RuntimeState.DataSession
        VAR previous := areas:CurrentWorkareaNO
        VAR target := VfpRiScope.OpenTarget(VfpRiScope.TablePath(table), areas, OUT VAR opened)
        TRY
            IF !requireCandidate .AND. !target:GoCold()
                THROW Error{"Could not flush referential integrity table: " + target:FullPath}
            ENDIF
            RETURN target:ProbeRiKey(tagName, sourceType, value, requireCandidate, FALSE)
        FINALLY
            TRY
                IF opened != 0
                    areas:CloseArea(opened)
                ENDIF
            FINALLY
                areas:CurrentWorkareaNO := previous
            END TRY
        END TRY

    PRIVATE METHOD RequireRiTable(table AS DbcTable) AS VOID
        IF table == NULL
            THROW Error{"Missing table in referential integrity rule for " + SELF:oDbcTable:ObjectName}
        ENDIF
        RETURN

    INTERNAL METHOD ProbeRiKey(tagName AS STRING, sourceType AS DbFieldType, value AS OBJECT, requireCandidate AS LOGIC, locked AS LOGIC, matches := NULL AS List<DWORD>) AS LOGIC
        VAR tag := SELF:RequireRiTag(tagName)
        VAR fieldType := SELF:RiType(tag)
        IF (requireCandidate .AND. !tag:Candidate) .OR. fieldType != sourceType
            THROW Error{"Incompatible referential integrity tag: " + tagName}
        ENDIF
        IF value IS STRING VAR text .AND. text:TrimEnd(c' '):Length > tag:RiWidth
            RETURN FALSE
        ENDIF
        IF locked
            RETURN tag:HasLiveRiKey(value, TRUE, requireCandidate)
        ENDIF
        USING VAR lease := SELF:PublicationGate:OpenAccess(RuntimeState.DataSession, SELF:FullPath, FALSE, SELF)
        RETURN tag:HasLiveRiKey(value, FALSE, requireCandidate, matches)

    INTERNAL PROPERTY HasRiRules AS LOGIC GET SELF:_restrictInsert != NULL .OR. SELF:_riUpdates != NULL .OR. SELF:_riDeletes != NULL

    INTERNAL PROPERTY RiRecordLength AS INT GET SELF:_RecordLength

    INTERNAL METHOD ReadRiRecord(record AS DWORD, buffer AS BYTE[]) AS VOID
        IF !SELF:_oStream:SafeReadAt(SELF:_getRecordPos(record), buffer, buffer:Length)
            THROW IOException{"Could not read the committed record for referential integrity: " + SELF:FullPath}
        ENDIF
        RETURN

    PRIVATE METHOD ReadRiValue(tag AS CdxTag, buffer AS BYTE[]) AS OBJECT
        IF tag:RiField > 0
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(buffer)
            ENDIF
            RETURN ((DbfColumn)SELF:_GetColumn(tag:RiField)):GetValue(buffer)
        ENDIF
        VAR session := RuntimeState.DataSession
        // At commit a parked owner's old area can already belong to another table.
        IF SELF:HasOtherAreas .AND. !Object.ReferenceEquals(session:GetRDD(SELF:Area), SELF)
            VAR reader := (DBFVFP)SELF:_storageContext:Areas:Find({area => area != SELF})
            RETURN reader:ReadRiValue(reader:RequireRiTag(tag:OrderName), buffer)
        ENDIF
        VAR saved := SELF:_ruleBuffer
        VAR validating := SELF:_validatingRule
        VAR previous := session:CurrentWorkareaNO
        TRY
            SELF:_ruleBuffer := buffer
            session:CurrentWorkareaNO := SELF:Area
            SELF:_validatingRule := TRUE
            RETURN tag:RiValue()
        FINALLY
            SELF:_validatingRule := validating
            SELF:_ruleBuffer := saved
            session:CurrentWorkareaNO := previous
        END TRY

    PRIVATE STATIC METHOD IsRiLive(buffer AS BYTE[]) AS LOGIC
        RETURN buffer != NULL .AND. buffer[0] != (BYTE)c'*'

    INTERNAL METHOD IsPublishedRiRecord(record AS DWORD, parentKey AS LOGIC) AS LOGIC
        // A pending deletion in this workarea makes the parent unavailable immediately.
        IF parentKey .AND. SELF:_Hot .AND. SELF:_RecNo == record .AND. SELF:_Deleted
            RETURN FALSE
        ENDIF
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        IF txn != NULL .AND. txn:TryGetRecord(record, OUT VAR staged)
            RETURN IsRiLive(staged)
        ENDIF
        VAR marker := BYTE[]{1}
        SELF:ReadRiRecord(record, marker)
        RETURN IsRiLive(marker)

    INTERNAL METHOD CollectRiChecks(before AS BYTE[], after AS BYTE[], checks AS List<VfpRiCheck>) AS VOID
        VAR wasLive := IsRiLive(before)
        VAR isLive := IsRiLive(after)
        TRY
            IF isLive .AND. SELF:_restrictInsert != NULL .AND. IIF(wasLive, SELF:_riUpdateTrigger, SELF:_riInsertTrigger) != VfpRiTrigger.Missing
                FOREACH VAR relation IN SELF:_restrictInsert
                    IF !SELF:CheckChildPolicy(relation, wasLive)
                        LOOP
                    ENDIF
                    VAR tag := SELF:RequireRiTag(relation:ChildTag)
                    VAR fieldType := SELF:RiType(tag)
                    VAR value := SELF:ReadRiValue(tag, after)
                    IF !wasLive .OR. !Object.Equals(value, SELF:ReadRiValue(tag, before))
                        VAR parent := SELF:oDbcTable:Database:FindTable(relation:ParentTable)
                        SELF:RequireRiTable(parent)
                        checks:Add(VfpRiCheck{parent, relation:ChildTag, relation:ParentTag, fieldType, value, TRUE, wasLive})
                    ENDIF
                NEXT
            ENDIF
            IF wasLive
                // A staged deletion may also contain an earlier key edit.
                IF SELF:_riUpdates != NULL .AND. (isLive .OR. HasRiEdit(before, after))
                    SELF:CollectParentRiChecks(SELF:_riUpdates, before, after, checks, TRUE)
                ENDIF
                IF !isLive
                    SELF:CollectParentRiChecks(SELF:_riDeletes, before, after, checks, FALSE)
                ENDIF
            ENDIF
        FINALLY
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
            ENDIF
        END TRY
        RETURN

    PRIVATE STATIC METHOD HasRiEdit(before AS BYTE[], after AS BYTE[]) AS LOGIC
        IF after != NULL
            // Byte zero is the deletion marker.
            FOR VAR index := 1 TO before:Length - 1
                IF before[index] != after[index]
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE METHOD CollectParentRiChecks(rules AS KeyValuePair<DbcRelation,DbcTable>[], before AS BYTE[], after AS BYTE[], ;
            checks AS List<VfpRiCheck>, editing AS LOGIC) AS VOID
        IF rules == NULL .OR. (editing .AND. after == NULL)
            RETURN
        ENDIF
        FOREACH VAR rule IN rules
            VAR action := CheckRiAction(rule:Value, rule:Key, IIF(editing, RiUpdate, RiDelete), ;
                IIF(editing, "Parent Update", "Parent Delete"), IIF(editing, SELF:_riUpdateTrigger, SELF:_riDeleteTrigger))
            IF action == VfpRiAction.Ignore
                LOOP
            ENDIF
            VAR cascade := action == VfpRiAction.Cascade
            VAR tag := SELF:RequireRiTag(rule:Key:ParentTag)
            VAR fieldType := SELF:RiType(tag)
            IF !tag:Candidate
                THROW Error{"Invalid referential integrity parent tag: " + tag:OrderName}
            ENDIF
            VAR original := SELF:ReadRiValue(tag, before)
            IF original == NULL .OR. original == DBNull.Value
                LOOP
            ENDIF
            // A key changed before a deletion was removed by the update.
            VAR replacement := IIF(after == NULL, NULL, SELF:ReadRiValue(tag, after))
            VAR changed := after != NULL .AND. !Object.Equals(original, replacement)
            IF changed == editing
                SELF:RequireRiTable(rule:Value)
                checks:Add(VfpRiCheck{rule:Value, rule:Key:ParentTag, rule:Key:ChildTag, fieldType, original, FALSE, editing, cascade, replacement})
            ENDIF
        NEXT
        RETURN

    INTERNAL METHOD ValidateRiChecks(checks AS List<VfpRiCheck>, scope AS VfpRiScope, staged AS LOGIC, locked := TRUE AS LOGIC) AS VOID
        VAR seen := IIF(staged .AND. checks:Count > 1, HashSet<ValueTuple<DbcTable, STRING, STRING, OBJECT, LOGIC>>{}, NULL)
        FOREACH VAR check IN checks
            IF seen != NULL .AND. !seen:Add(ValueTuple.Create(check:Table, check:SourceTag, check:TargetTag, check:Value, check:RequiresParent))
                LOOP
            ENDIF
            IF check:RequiresParent
                IF check:Value == NULL .OR. check:Value == DBNull.Value .OR. ;
                    !scope:Resolve(check:Table):ProbeRiKey(check:TargetTag, check:FieldType, check:Value, TRUE, locked)
                    SELF:RejectRiChild()
                ENDIF
            ELSEIF (!staged .OR. !SELF:ProbeRiKey(check:SourceTag, check:FieldType, check:Value, TRUE, locked)) .AND. ;
                    scope:Resolve(check:Table):ProbeRiKey(check:TargetTag, check:FieldType, check:Value, FALSE, locked)
                SELF:RejectRiParent(check:Editing)
            ENDIF
        NEXT
        RETURN

    PRIVATE METHOD RejectRiChild() AS VOID
        VAR failure := Error{"Insert restrict rule violated for " + SELF:oDbcTable:ObjectName + "."}
        failure:SubCode := 1539u
        THROW failure

    PRIVATE METHOD RejectRiParent(editing AS LOGIC) AS VOID
        THROW Error{IIF(editing, "Update", "Delete") + " restrict rule violated for " + SELF:oDbcTable:ObjectName + "."}

    PRIVATE METHOD StructuralRiBag() AS CdxOrderBag
        VAR bag := SELF:_indexList:Bags:FirstOrDefault({ item => item:Structural })
        IF bag == NULL
            VAR previous := SELF:_indexList:CurrentOrder
            TRY
                SELF:OpenStructuralIndex()
            FINALLY
                SELF:_indexList:CurrentOrder := previous
            END TRY
            bag := SELF:_indexList:Bags:First({ item => item:Structural })
        ENDIF
        RETURN bag

    PRIVATE METHOD BeginRiWrite(checks AS List<VfpRiCheck>) AS VfpRiScope
        VAR scope := VfpRiScope{}
        TRY
            VAR writer := SELF:StructuralRiBag()
            VAR bags := SortedDictionary<STRING, CdxOrderBag>{StringComparer.OrdinalIgnoreCase}
            bags:Add(writer:FullPath, writer)
            IF checks != NULL
                FOREACH VAR check IN checks
                    SELF:AddRiDependency(scope, bags, check:Table)
                NEXT
            ELSEIF SELF:_restrictInsert != NULL .AND. SELF:_riInsertTrigger != VfpRiTrigger.Missing
                FOREACH VAR relation IN SELF:_restrictInsert
                    SELF:AddRiDependency(scope, bags, SELF:oDbcTable:Database:FindTable(relation:ParentTable))
                NEXT
            ENDIF
            FOREACH VAR bag IN bags:Values
                IF Object.ReferenceEquals(writer, bag)
                    scope:WriterLock := CandidateWriteLock{bag}
                ELSE
                    scope:AcquireDependency(bag)
                ENDIF
            NEXT
            scope:OrdinaryWriter := SELF
            SELF:_riWriteScope := scope
            RETURN scope
        CATCH ex AS TimeoutException
            scope:Dispose()
            THROW RddError{ex, Gencode.EG_LOCK_ERROR, Subcodes.ERDD_WRITE_LOCK}
        CATCH
            scope:Dispose()
            THROW
        END TRY

    PRIVATE METHOD AddRiDependency(scope AS VfpRiScope, bags AS SortedDictionary<STRING, CdxOrderBag>, table AS DbcTable) AS VOID
        SELF:RequireRiTable(table)
        VAR bag := scope:Resolve(table):StructuralRiBag()
        IF !bags:ContainsKey(bag:FullPath)
            bags:Add(bag:FullPath, bag)
        ENDIF
        RETURN

    INTERNAL METHOD ClearRiWriteScope() AS VOID
        SELF:_riWriteScope := NULL
        RETURN

    PRIVATE METHOD GoColdWithRi() AS LOGIC
        LOCAL scope := NULL AS VfpRiScope
        TRY
            IF !SELF:_NewRecord
                VAR before := BYTE[]{SELF:_RecordLength}
                SELF:ReadRiRecord(SELF:_RecNo, before)
                IF SELF:_NullColumn != NULL
                    SELF:_NullColumn:PutValue(0, SELF:_RecordBuffer)
                ENDIF
                VAR checks := List<VfpRiCheck>{}
                SELF:CollectRiChecks(before, SELF:_RecordBuffer, checks)
                IF checks:Count != 0
                    scope := SELF:BeginRiWrite(checks)
                    SELF:ValidateRiChecks(checks, scope, FALSE)
                ENDIF
            ENDIF
        CATCH ex AS Exception
            scope?:Dispose()
            SELF:_Hot := FALSE
            SELF:_BufferValid := FALSE
            SELF:_InvalidateInputBuffer()
            IF SELF:_pendingMemoChanges != NULL
                SELF:ReleasePendingMemoBlocks(FALSE)
            ENDIF
            SELF:_ReportVfpWriteError(ex, "DBFVFP.GoCold")
            RETURN FALSE
        END TRY
        USING VAR lease := scope
        RETURN SELF:GoColdPublication()
END CLASS

    INTERNAL SEALED CLASS VfpRiScope IMPLEMENTS IDisposable
        // The physical reservation is possible only once DBF.Open has a stream.
        [ThreadStatic];
        INTERNAL STATIC CommitOpen AS DbPublicationGate

        PRIVATE INITONLY _targets AS Dictionary<STRING, IRdd>
        PRIVATE INITONLY _session AS DataSession
        PRIVATE INITONLY _context AS DbCommitContext
        PRIVATE INITONLY _opened := List<DWORD>{} AS List<DWORD>
        PRIVATE INITONLY _locks := List<CdxOrderBag>{} AS List<CdxOrderBag>
        INTERNAL OrdinaryWriter AS DBFVFP
        INTERNAL WriterLock AS CandidateWriteLock

        INTERNAL CONSTRUCTOR(context := NULL AS DbCommitContext)
            SELF:_context := context
            IF context == NULL
                SELF:_targets := Dictionary<STRING, IRdd>{StringComparer.OrdinalIgnoreCase}
            ENDIF
            SELF:_session := RuntimeState.DataSession

        INTERNAL METHOD Bind(rdd AS DBFVFP) AS VOID
            SELF:_targets[rdd:FullPath] := rdd
            RETURN

        INTERNAL METHOD Resolve(table AS DbcTable, writable := FALSE AS LOGIC) AS DBFVFP
            VAR path := TablePath(table)
            LOCAL existing AS IRdd
            IF IIF(SELF:_context != NULL, SELF:_context:TryGetTarget(path, OUT existing), SELF:_targets:TryGetValue(path, OUT existing))
                RETURN (DBFVFP)existing
            ENDIF
            VAR target := OpenTarget(path, SELF:_session, OUT VAR opened, SELF:_context != NULL, writable)
            IF opened != 0
                SELF:_opened:Add(opened)
            ENDIF
            IF SELF:_context != NULL
                SELF:_context:RegisterTarget(path, target)
            ELSE
                SELF:_targets:Add(path, target)
            ENDIF
            RETURN target

        INTERNAL STATIC METHOD TablePath(table AS DbcTable) AS STRING
            RETURN DbTransactionSession.NormalizePath(Path.Combine(Path.GetDirectoryName(table:Database:FileName), table:Path))

        INTERNAL STATIC METHOD OpenTarget(path AS STRING, session AS DataSession, opened OUT DWORD, waitForPublication := FALSE AS LOGIC, writable := FALSE AS LOGIC) AS DBFVFP
            opened := 0
            LOCAL readOnlyArea := NULL AS DBFVFP
            FOREACH VAR number IN session:OpenAliases:Values
                IF session:GetRDD(number) IS DBFVFP VAR fox .AND. ;
                    String.Equals(fox:FullPath, path, StringComparison.OrdinalIgnoreCase)
                    // A read probe may be followed by a cascade on the same cached target.
                    IF fox:IsAttachedReader .AND. fox:_storageContext:Writer IS DBFVFP VAR owner
                        IF Object.ReferenceEquals(session:GetRDD(owner:Area), owner) .OR. waitForPublication
                            RETURN owner
                        ENDIF
                        // Rebind a parked writer while a cascade evaluates its rules and index expressions.
                        writable := TRUE
                        EXIT
                    ENDIF
                    IF !writable .OR. !fox:ReadOnly
                        RETURN fox
                    ENDIF
                    readOnlyArea := fox
                ENDIF
            NEXT
            IF readOnlyArea != NULL
                RETURN readOnlyArea
            ENDIF
            VAR previous := session:CurrentWorkareaNO
            VAR priorOpen := CommitOpen
            CommitOpen := IIF(waitForPublication, DbPublicationGate.ForPath(path), NULL)
            TRY
                IF !CoreDb.UseArea(TRUE, "DBFVFP", path, "_RI" + Guid.NewGuid():ToString("N"):Substring(0, 7), TRUE, !writable)
                    THROW RuntimeState.LastRddError ?? Error{"Could not open referential integrity table: " + path}
                ENDIF
                VAR target := (DBFVFP)session:CurrentWorkarea
                target:IsRiLookup := !writable
                opened := target:Area
                RETURN target
            FINALLY
                CommitOpen := priorOpen
                session:CurrentWorkareaNO := previous
            END TRY

        INTERNAL METHOD RegisterCommitTable(rdd AS DBFVFP) AS VOID
            VAR path := rdd:FullPath
            SELF:_context:Reserve(path, { => rdd:PublicationGate:ReserveForCommit(SELF:_context, SELF:_session, path, rdd) })
            RETURN

        INTERNAL METHOD RegisterCommitBag(bag AS CdxOrderBag) AS VOID
            SELF:_context:RegisterLock(bag:FullPath, { => SELF:AcquireDependency(bag) }, TRUE)
            RETURN

        INTERNAL METHOD AcquireDependency(bag AS CdxOrderBag) AS VOID
            IF bag:Shared
                IF SELF:_context == NULL
                    bag:AcquireCommitXLock()
                    SELF:_locks:Add(bag)
                ELSE
                    bag:AcquireForCommit(SELF:_context, NULL)
                ENDIF
                // The dependency may have opened while another process was publishing it.
                bag:RefreshFromCurrentStorage(TRUE)
            ENDIF
            RETURN

        PUBLIC METHOD Dispose() AS VOID
            VAR cleanup := DbCleanup{}
            IF SELF:WriterLock != NULL
                cleanup:Run({ => SELF:WriterLock:Dispose() })
                SELF:WriterLock := NULL
            ENDIF
            SELF:OrdinaryWriter?.ClearRiWriteScope()
            FOR VAR index := SELF:_locks:Count - 1 DOWNTO 0
                VAR bag := SELF:_locks[index]
                cleanup:Run({ => bag:ReleaseCommitXLock() })
            NEXT
            SELF:_locks:Clear()
            VAR previous := SELF:_session:CurrentWorkareaNO
            TRY
                FOR VAR index := SELF:_opened:Count - 1 DOWNTO 0
                    VAR area := SELF:_opened[index]
                    TRY
                        IF SELF:_session:CloseArea(area)
                            SELF:_opened:RemoveAt(index)
                        ELSE
                            cleanup:Add(IOException{"Could not close RI dependency workarea " + area:ToString()})
                        ENDIF
                    CATCH ex AS Exception
                        cleanup:Add(ex)
                    END TRY
                NEXT
            FINALLY
                SELF:_session:CurrentWorkareaNO := previous
            END TRY
            cleanup:Check()
            RETURN
    END CLASS

    INTERNAL SEALED CLASS VfpRiCheck
        INTERNAL INITONLY Table AS DbcTable
        INTERNAL INITONLY SourceTag AS STRING
        INTERNAL INITONLY TargetTag AS STRING
        INTERNAL INITONLY FieldType AS DbFieldType
        INTERNAL INITONLY Value AS OBJECT
        INTERNAL INITONLY RequiresParent AS LOGIC
        INTERNAL INITONLY Editing AS LOGIC
        INTERNAL INITONLY Cascade AS LOGIC
        INTERNAL INITONLY Replacement AS OBJECT

        INTERNAL CONSTRUCTOR(table AS DbcTable, sourceTag AS STRING, targetTag AS STRING, fieldType AS DbFieldType, ;
                value AS OBJECT, requiresParent AS LOGIC, editing AS LOGIC, cascade := FALSE AS LOGIC, replacement := NULL AS OBJECT)
            SELF:Table := table
            SELF:SourceTag := sourceTag
            SELF:TargetTag := targetTag
            SELF:FieldType := fieldType
            SELF:Value := value
            SELF:RequiresParent := requiresParent
            SELF:Editing := editing
            SELF:Cascade := cascade
            SELF:Replacement := replacement
    END CLASS

    INTERNAL SEALED CLASS DbfVfpTransactionTable INHERIT DbfTransactionTable
        PRIVATE _riScope AS VfpRiScope
        PRIVATE _riChecks AS List<VfpRiCheck>

        INTERNAL CONSTRUCTOR(session AS DataSession, path AS STRING, temporary AS LOGIC)
            SUPER(session, path, temporary)

        PUBLIC OVERRIDE METHOD RegisterDependencies(context AS DbCommitContext) AS VOID
            VAR rdd := (DBFVFP)SELF:_preparedRdd
            IF !rdd:HasRiRules .OR. SELF:_stagedRecords:Count == 0
                RETURN
            ENDIF
            SELF:_riChecks := List<VfpRiCheck>{}
            VAR committedCount := rdd:GetCommittedRecordCount()
            VAR original := BYTE[]{rdd:RiRecordLength}
            FOREACH VAR entry IN SELF:_stagedRecords
                LOCAL before := NULL AS BYTE[]
                IF entry:Key <= committedCount
                    rdd:ReadRiRecord(entry:Key, original)
                    before := original
                ENDIF
                rdd:CollectRiChecks(before, entry:Value, SELF:_riChecks)
            NEXT
            IF SELF:_riChecks:Count != 0
                SELF:_riScope := VfpRiScope{context}
                SELF:_riScope:RegisterCommitBag(rdd:RequireRiTag(SELF:_riChecks[0]:SourceTag):OrderBag)
                VAR dependencies := HashSet<DbcTable>{}
                FOREACH VAR check IN SELF:_riChecks
                    IF dependencies:Add(check:Table)
                        VAR target := SELF:_riScope:Resolve(check:Table)
                        SELF:_riScope:RegisterCommitTable(target)
                        SELF:_riScope:RegisterCommitBag(target:RequireRiTag(check:TargetTag):OrderBag)
                    ENDIF
                NEXT
            ENDIF
            RETURN

        PUBLIC OVERRIDE METHOD ValidateCommit() AS VOID
            IF SELF:_riScope != NULL
                ((DBFVFP)SELF:_preparedRdd):ValidateRiChecks(SELF:_riChecks, SELF:_riScope, TRUE)
            ENDIF
            RETURN

        PUBLIC OVERRIDE METHOD AbortPrepare() AS VOID
            TRY
                SELF:_riScope?:Dispose()
                SELF:_riScope := NULL
            FINALLY
                SELF:_riChecks := NULL
                SUPER:AbortPrepare()
            END TRY
            RETURN
    END CLASS

END NAMESPACE
