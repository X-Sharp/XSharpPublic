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
    PRIVATE _restrictUpdate AS KeyValuePair<DbcRelation,DbcTable>[]
    PRIVATE _restrictDelete AS KeyValuePair<DbcRelation,DbcTable>[]
    PRIVATE CONST RiUpdate := 0 AS INT
    PRIVATE CONST RiDelete := 1 AS INT
    PRIVATE CONST RiInsert := 2 AS INT
    PRIVATE _riInsertTrigger AS LOGIC
    PRIVATE _riUpdateTrigger AS LOGIC
    PRIVATE METHOD LoadRiRules(table AS DbcTable) AS VOID
        VAR updateTrigger := SELF:IsBuilderTrigger(table, DatabasePropertyType.UpdateTrigger, "update")
        IF table:Relations:Any({ relation => IsRiRestrict(relation, RiInsert) })
            SELF:_riInsertTrigger := SELF:IsBuilderTrigger(table, DatabasePropertyType.InsertTrigger, "insert")
            SELF:_riUpdateTrigger := updateTrigger
            IF SELF:_riInsertTrigger .OR. SELF:_riUpdateTrigger
                SELF:_restrictInsert := table:Relations:Where({ relation => IsRiRestrict(relation, RiInsert) }):ToArray()
            ENDIF
        ENDIF
        IF updateTrigger
            SELF:_restrictUpdate := FindIncomingRestrictions(table, RiUpdate)
        ENDIF
        IF SELF:IsBuilderTrigger(table, DatabasePropertyType.DeleteTrigger, "delete")
            SELF:_restrictDelete := FindIncomingRestrictions(table, RiDelete)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD IsRiRestrict(relation AS DbcRelation, position AS INT) AS LOGIC
        VAR policy := relation:RIInfo
        RETURN policy != NULL .AND. policy:Length == 3 .AND. Char.ToUpperInvariant(policy[position]) == c'R'

    PRIVATE STATIC METHOD FindIncomingRestrictions(table AS DbcTable, position AS INT) AS KeyValuePair<DbcRelation,DbcTable>[]
        VAR rules := List<KeyValuePair<DbcRelation,DbcTable>>{}
        FOREACH VAR child IN table:Database:Tables
            FOREACH VAR relation IN child:Relations
                IF IsRiRestrict(relation, position) .AND. ;
                    String.Equals(relation:ParentTable, table:ObjectName, StringComparison.OrdinalIgnoreCase)
                    rules:Add(KeyValuePair<DbcRelation,DbcTable>{relation, child})
                ENDIF
            NEXT
        NEXT
        RETURN IIF(rules:Count == 0, NULL, rules:ToArray())

    OVERRIDE METHOD Delete() AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:_restrictDelete != NULL
            IF !SELF:_CheckReadOnlyWrite()
                RETURN FALSE
            ENDIF
            SELF:ForceRel()
            TRY
                IF SELF:_readRecord() .AND. SELF:_isValid .AND. !SELF:_Deleted
                    SELF:ValidateParentRestriction(SELF:_restrictDelete, FALSE)
                ENDIF
            CATCH ex AS Exception
                SELF:_dbfError(ex, Subcodes.ERDD_DATATYPE, Gencode.EG_DATATYPE, "DBFVFP.Delete", FALSE)
                RETURN FALSE
            END TRY
        ENDIF
        RETURN SUPER:Delete()

    PRIVATE METHOD ValidateParentRestriction(rules AS KeyValuePair<DbcRelation,DbcTable>[], editing AS LOGIC) AS VOID
        IF rules == NULL
            RETURN
        ENDIF
        FOREACH VAR rule IN rules
            VAR tag := SELF:RequireRiTag(rule:Key:ParentTag)
            VAR column := SELF:RequireRiColumn(tag)
            IF !tag:Candidate
                THROW Error{"Invalid referential integrity parent tag: " + tag:OrderName}
            ENDIF
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
            ENDIF
            VAR original := column:GetValue(SELF:_RecordBuffer)
            IF original == NULL .OR. original == DBNull.Value
                LOOP
            ENDIF
            IF editing .AND. Object.Equals(original, SELF:GetValue(column:Ordinal))
                LOOP
            ENDIF
            IF SELF:HasRiMatch(rule:Value, rule:Key:ChildTag, column, original, FALSE)
                SELF:RejectRiParent(editing)
            ENDIF
        NEXT
        RETURN

    PRIVATE METHOD IsBuilderTrigger(table AS DbcTable, propertyId AS DatabasePropertyType, operation AS STRING) AS LOGIC
        VAR trigger := table:Properties:GetValue<STRING>(propertyId)
        RETURN String.Equals(trigger?:Trim(), "__ri_" + operation + "_" + table:ObjectName:Replace(c' ', c'_') + "()", StringComparison.OrdinalIgnoreCase)

    PRIVATE METHOD ValidateRestrictInsert(editing AS LOGIC) AS VOID
        IF !IIF(editing, SELF:_riUpdateTrigger, SELF:_riInsertTrigger)
            RETURN
        ENDIF
        FOREACH VAR relation IN SELF:_restrictInsert
            VAR childTag := SELF:RequireRiTag(relation:ChildTag)
            VAR childColumn := SELF:RequireRiColumn(childTag)
            VAR value := SELF:GetValue(childColumn:Ordinal)
            IF editing
                IF SELF:_NullColumn != NULL
                    SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
                ENDIF
                VAR oldValue := childColumn:GetValue(SELF:_RecordBuffer)
                IF Object.Equals(value, oldValue)
                    LOOP
                ENDIF
            ENDIF
            IF value == NULL .OR. value == DBNull.Value .OR. !SELF:HasRiParent(relation, childColumn, value)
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

    PRIVATE METHOD RequireRiColumn(tag AS CdxTag) AS DbfColumn
        VAR column := SELF:_GetColumn(SELF:FieldIndex(tag:Expression:Trim())) ASTYPE DbfColumn
        IF column == NULL .OR. (column:FieldType != DbFieldType.Integer .AND. column:FieldType != DbFieldType.Character)
            THROW Error{"Unsupported referential integrity key: " + tag:Expression}
        ENDIF
        RETURN column

    PRIVATE METHOD HasRiParent(relation AS DbcRelation, childColumn AS DbfColumn, value AS OBJECT) AS LOGIC
        VAR database := SELF:oDbcTable:Database
        VAR parent := database:FindTable(relation:ParentTable)
        RETURN SELF:HasRiMatch(parent, relation:ParentTag, childColumn, value, TRUE)

    PRIVATE METHOD HasRiMatch(table AS DbcTable, tagName AS STRING, sourceColumn AS DbfColumn, value AS OBJECT, requireCandidate AS LOGIC) AS LOGIC
        SELF:RequireRiTable(table)
        IF SELF:_riWriteScope != NULL
            RETURN SELF:_riWriteScope:Resolve(table):ProbeRiKey(tagName, sourceColumn:FieldType, value, requireCandidate, TRUE)
        ENDIF
        VAR areas := RuntimeState.DataSession
        VAR previous := areas:CurrentWorkareaNO
        VAR target := VfpRiScope.OpenTarget(VfpRiScope.TablePath(table), areas, OUT VAR opened)
        TRY
            IF !requireCandidate .AND. !target:GoCold()
                THROW Error{"Could not flush referential integrity table: " + target:FullPath}
            ENDIF
            RETURN target:ProbeRiKey(tagName, sourceColumn:FieldType, value, requireCandidate, FALSE)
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
        IF table == NULL .OR. table:ObjectID == SELF:oDbcTable:ObjectID
            THROW Error{"Missing or self-referencing table in referential integrity rule for " + SELF:oDbcTable:ObjectName}
        ENDIF
        RETURN

    PRIVATE METHOD ProbeRiKey(tagName AS STRING, sourceType AS DbFieldType, value AS OBJECT, requireCandidate AS LOGIC, locked AS LOGIC) AS LOGIC
        VAR tag := SELF:RequireRiTag(tagName)
        VAR column := SELF:RequireRiColumn(tag)
        IF (requireCandidate .AND. !tag:Candidate) .OR. tag:IsConditional .OR. ;
            (!tag:Candidate .AND. tag:Unique) .OR. column:FieldType != sourceType
            THROW Error{"Incompatible referential integrity tag: " + tagName}
        ENDIF
        IF value IS STRING VAR text .AND. text:TrimEnd(c' '):Length > column:Length
            RETURN FALSE
        ENDIF
        IF locked
            RETURN tag:HasLiveRiKey(value, TRUE, requireCandidate)
        ENDIF
        USING VAR lease := SELF:PublicationGate:OpenAccess(RuntimeState.DataSession, SELF:FullPath, FALSE)
        RETURN tag:HasLiveRiKey(value, FALSE, requireCandidate)

    INTERNAL PROPERTY HasRiRules AS LOGIC GET SELF:_restrictInsert != NULL .OR. SELF:_restrictUpdate != NULL .OR. SELF:_restrictDelete != NULL

    INTERNAL PROPERTY RiRecordLength AS INT GET SELF:_RecordLength

    INTERNAL METHOD ReadRiRecord(record AS DWORD, buffer AS BYTE[]) AS VOID
        IF !SELF:_oStream:SafeReadAt(SELF:_getRecordPos(record), buffer, buffer:Length)
            THROW IOException{"Could not read the committed record for referential integrity: " + SELF:FullPath}
        ENDIF
        RETURN

    PRIVATE METHOD ReadRiValue(column AS DbfColumn, buffer AS BYTE[]) AS OBJECT
        IF SELF:_NullColumn != NULL
            SELF:_NullColumn:GetValue(buffer)
        ENDIF
        RETURN column:GetValue(buffer)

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
            IF isLive .AND. IIF(wasLive, SELF:_riUpdateTrigger, SELF:_riInsertTrigger)
                FOREACH VAR relation IN SELF:_restrictInsert
                    VAR column := SELF:RequireRiColumn(SELF:RequireRiTag(relation:ChildTag))
                    VAR value := SELF:ReadRiValue(column, after)
                    IF !wasLive .OR. !Object.Equals(value, SELF:ReadRiValue(column, before))
                        VAR parent := SELF:oDbcTable:Database:FindTable(relation:ParentTable)
                        SELF:RequireRiTable(parent)
                        checks:Add(VfpRiCheck{parent, relation:ChildTag, relation:ParentTag, column:FieldType, value, TRUE, wasLive})
                    ENDIF
                NEXT
            ENDIF
            IF wasLive
                SELF:CollectParentRiChecks(SELF:_restrictUpdate, before, after, checks, TRUE)
                IF !isLive
                    SELF:CollectParentRiChecks(SELF:_restrictDelete, before, after, checks, FALSE)
                ENDIF
            ENDIF
        FINALLY
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
            ENDIF
        END TRY
        RETURN

    PRIVATE METHOD CollectParentRiChecks(rules AS KeyValuePair<DbcRelation,DbcTable>[], before AS BYTE[], after AS BYTE[], ;
            checks AS List<VfpRiCheck>, editing AS LOGIC) AS VOID
        IF rules == NULL .OR. (editing .AND. after == NULL)
            RETURN
        ENDIF
        FOREACH VAR rule IN rules
            VAR tag := SELF:RequireRiTag(rule:Key:ParentTag)
            VAR column := SELF:RequireRiColumn(tag)
            IF !tag:Candidate
                THROW Error{"Invalid referential integrity parent tag: " + tag:OrderName}
            ENDIF
            VAR original := SELF:ReadRiValue(column, before)
            IF original == NULL .OR. original == DBNull.Value
                LOOP
            ENDIF
            // A key changed before a deletion was removed by the update.
            VAR changed := after != NULL .AND. !Object.Equals(original, SELF:ReadRiValue(column, after))
            IF changed == editing
                SELF:RequireRiTable(rule:Value)
                checks:Add(VfpRiCheck{rule:Value, rule:Key:ParentTag, rule:Key:ChildTag, column:FieldType, original, FALSE, editing})
            ENDIF
        NEXT
        RETURN

    INTERNAL METHOD ValidateRiChecks(checks AS List<VfpRiCheck>, scope AS VfpRiScope, staged AS LOGIC) AS VOID
        VAR seen := IIF(staged, HashSet<ValueTuple<DbcTable, STRING, STRING, OBJECT, LOGIC>>{}, NULL)
        FOREACH VAR check IN checks
            IF seen != NULL .AND. !seen:Add(ValueTuple.Create(check:Table, check:SourceTag, check:TargetTag, check:Value, check:RequiresParent))
                LOOP
            ENDIF
            IF check:RequiresParent
                IF check:Value == NULL .OR. check:Value == DBNull.Value .OR. ;
                    !scope:Resolve(check:Table):ProbeRiKey(check:TargetTag, check:FieldType, check:Value, TRUE, TRUE)
                    SELF:RejectRiChild()
                ENDIF
            ELSEIF (!staged .OR. !SELF:ProbeRiKey(check:SourceTag, check:FieldType, check:Value, TRUE, TRUE)) .AND. ;
                    scope:Resolve(check:Table):ProbeRiKey(check:TargetTag, check:FieldType, check:Value, FALSE, TRUE)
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
            ELSEIF SELF:_riInsertTrigger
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
        bags[bag:FullPath] := bag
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
            IF ex IS Error VAR error .AND. error:SubCode != 0
                SELF:_dbfError(ex, error:SubCode, Gencode.EG_DATATYPE, "DBFVFP.GoCold", FALSE)
            ELSE
                SELF:_dbfError(ex, Subcodes.ERDD_DATATYPE, Gencode.EG_DATATYPE, "DBFVFP.GoCold", FALSE)
            ENDIF
            RETURN FALSE
        END TRY
        USING VAR lease := scope
        RETURN SUPER:GoCold()
END CLASS

    INTERNAL SEALED CLASS VfpRiScope IMPLEMENTS IDisposable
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

        INTERNAL METHOD Resolve(table AS DbcTable) AS DBFVFP
            VAR path := TablePath(table)
            LOCAL existing AS IRdd
            IF IIF(SELF:_context != NULL, SELF:_context:TryGetTarget(path, OUT existing), SELF:_targets:TryGetValue(path, OUT existing))
                RETURN (DBFVFP)existing
            ENDIF
            VAR target := OpenTarget(path, SELF:_session, OUT VAR opened, SELF:_context != NULL)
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

        INTERNAL STATIC METHOD OpenTarget(path AS STRING, session AS DataSession, opened OUT DWORD, waitForPublication := FALSE AS LOGIC) AS DBFVFP
            opened := 0
            FOREACH VAR number IN session:OpenAliases:Values
                IF session:GetRDD(number) IS DBFVFP VAR fox .AND. ;
                    String.Equals(fox:FullPath, path, StringComparison.OrdinalIgnoreCase)
                    RETURN fox
                ENDIF
            NEXT
            VAR previous := session:CurrentWorkareaNO
            USING VAR lease := DbPublicationGate.ForPath(path):OpenAccess(session, path, waitForPublication)
            TRY
                IF !CoreDb.UseArea(TRUE, "DBFVFP", path, "_RI" + Guid.NewGuid():ToString("N"):Substring(0, 7), TRUE, TRUE)
                    THROW Error{"Could not open referential integrity table: " + path}
                ENDIF
                VAR target := (DBFVFP)session:CurrentWorkarea
                target:IsRiLookup := TRUE
                opened := target:Area
                RETURN target
            FINALLY
                session:CurrentWorkareaNO := previous
            END TRY

        INTERNAL METHOD RegisterCommitTable(rdd AS DBFVFP) AS VOID
            VAR path := rdd:FullPath
            SELF:_context:Reserve(path, { => rdd:PublicationGate:ReserveForCommit(SELF:_context, SELF:_session, path) })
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
                    bag:AcquireForCommit(SELF:_context)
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

        INTERNAL CONSTRUCTOR(table AS DbcTable, sourceTag AS STRING, targetTag AS STRING, fieldType AS DbFieldType, ;
                value AS OBJECT, requiresParent AS LOGIC, editing AS LOGIC)
            SELF:Table := table
            SELF:SourceTag := sourceTag
            SELF:TargetTag := targetTag
            SELF:FieldType := fieldType
            SELF:Value := value
            SELF:RequiresParent := requiresParent
            SELF:Editing := editing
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
