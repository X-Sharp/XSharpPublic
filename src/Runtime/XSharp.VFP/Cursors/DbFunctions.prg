//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.RDD
USING XSharp.Internal

INTERNAL FUNCTION _DoInArea<T>(uArea as Usual, action as @@Func<T>, defaultValue as T, cFunction as STRING, nArg as DWORD) as T
    IF IsNil(uArea)
        RETURN (T) IIF(Used(), action(), defaultValue)
    ELSEIF IsNumeric(uArea)
        RETURN (T) (uArea)->(IIF(Used(), action(), defaultValue))
    ENDIF
    VAR curArea := RuntimeState.CurrentWorkarea
    VAR newArea := VoDb.SymSelect(uArea)
    RuntimeState.CurrentWorkarea := curArea
    IF newArea == 0
        THROW Error.VoDbError( EG_ARG, EDB_BADALIAS, cFunction, nameof(uArea), nArg, <OBJECT>{uArea}  )
    ENDIF
    RETURN (T) (newArea)->(action())

// The last 2 params in the function calls below determine the error message generated when the uArea parameter
// is an non existing alias
// The number should match the position of the uArea parameter in the parameter list of the original parameters list
//

/// <include file="VFPDocs.xml" path="Runtimefunctions/candidate/*" />
[FoxProFunction("CANDIDATE", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION Candidate( nIndexNumber , uArea) AS LOGIC CLIPPER
    VAR uTag := FoxTagInfo.TagNumber(nIndexNumber, __FUNCTION__)
    RETURN _DoInArea(uArea, { => FoxTagInfo.TypeName(uTag) == "CANDIDATE" } , FALSE,__FUNCTION__,2)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/cdx/*" />
[FoxProFunction("CDX", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION  Cdx (nIndexNumber , uArea)  AS USUAL CLIPPER
    RETURN _DoInArea(uArea, { => (String) DbOrderInfo(DBOI_INDEXNAME, NIL, nIndexNumber) } , "",__FUNCTION__,2)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/cpdbf/*" />
[FoxProFunction("CPDBF", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION CpDbf( uArea) AS LONG CLIPPER
    RETURN _DoInArea(uArea, { => (LONG) DbInfo(DBI_CODEPAGE) } , 0,__FUNCTION__,1)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/descending/*" />
[FoxProFunction("DESCENDING", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Descending( uIndex, uArea) AS USUAL CLIPPER
    RETURN _DoInArea(uArea, { => (LOGIC) DbOrderInfo(DBOI_ISDESC, NIL, uIndex) } , FALSE,__FUNCTION__,2)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/field/*" />
[FoxProFunction("FIELD", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Field( uField , uArea, nFlag) AS STRING CLIPPER
    LOCAL nInfo as LONG
    Default( REF nFlag, 0)
    IF nFlag == 1
        nInfo := DBS_CAPTION
    ELSE
        nInfo := DBS_NAME
    ENDIF
    IF IsString(uField)
        RETURN _DoInArea(uArea, { => (STRING) DbFieldInfo(nInfo, uField) } , "",__FUNCTION__,2)
    ELSEIF IsNumeric(uField)
        RETURN _DoInArea(uArea, { => (STRING) DbFieldInfo(nInfo, uField) } , "",__FUNCTION__,2)
    ELSE
        RETURN ""
    ENDIF

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/filter/*" />
[FoxProFunction("FILTER", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Filter( uArea ) AS USUAL CLIPPER
    RETURN _DoInArea(uArea, { => (STRING) DbInfo(DBI_DBFILTER) } , "",__FUNCTION__,1)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/fldcount/*" />
[FoxProFunction("FLDCOUNT", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION FldCount( ) AS USUAL CLIPPER
    RETURN FCount()

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/for/*" />
[FoxProFunction("FOR", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION For( nIndexNumber , uArea) AS STRING CLIPPER
    RETURN _DoInArea(uArea, { => (String) DbOrderInfo(DBOI_CONDITION, NIL, nIndexNumber) } , "",__FUNCTION__,2)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/idxcollate/*" />
[FoxProFunction("IDXCOLLATE", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION IdxCollate( uIndex, nIndex, uArea) AS STRING CLIPPER
    RETURN _DoInArea(uArea, { => (String) DbOrderInfo(DBOI_COLLATION, uIndex, nIndex) } , "",__FUNCTION__,3)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/isflocked/*" />
[FoxProFunction("ISFLOCKED", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION IsFlocked( uArea ) AS LOGIC CLIPPER
    RETURN _DoInArea(uArea, { => (LOGIC) DbInfo(DBI_ISFLOCK) .OR. ;
        (RuntimeState.Workareas:CurrentWorkarea IS IVfpBufferedDml VAR buffer .AND. buffer:HasSiblingLock(0, TRUE)) }, FALSE,__FUNCTION__,1)

/// <include file="VFPDocs.xml" path="Runtimefunctions/isexclusive/*" />
[FoxProFunction("ISEXCLUSIVE", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION IsExclusive( uArea, nType) AS LOGIC CLIPPER
    IF !IsNil(nType) .AND. (INT) nType == 2
        RETURN FALSE
    ENDIF

    LOCAL nArea := _AreaFromParam(uArea) AS DWORD
    IF nArea == 0
        RETURN FALSE
    ENDIF

    VAR nOldArea := RuntimeState.CurrentWorkarea
    RuntimeState.CurrentWorkarea := nArea
    TRY
        RETURN !(LOGIC) DbInfo(DBI_SHARED)
    FINALLY
        RuntimeState.CurrentWorkarea := nOldArea
    END TRY

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/isreadonly/*" />
[FoxProFunction("ISREADONLY", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION IsReadOnly( uArea ) AS LOGIC CLIPPER
    // nWorkArea = 0 means current DBF - nor supported yet
    IF !IsNil(uArea) .AND. IsNumeric(uArea) .AND. (INT) uArea == 0
        RETURN FALSE
    ENDIF

    LOCAL nArea := _AreaFromParam(uArea) AS DWORD

    IF nArea == 0
        RETURN FALSE
    ENDIF

    VAR nOldArea := RuntimeState.CurrentWorkarea
    RuntimeState.CurrentWorkarea := nArea
    TRY
        RETURN (LOGIC) DbInfo(DBI_READONLY)
    FINALLY
        RuntimeState.CurrentWorkarea := nOldArea
    END TRY

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/isrlocked/*" />
[FoxProFunction("ISRLOCKED", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION IsRlocked( nRecordNumber, uArea ) AS LOGIC CLIPPER
    RETURN _DoInArea(uArea, { =>
        VAR rdd := RuntimeState.Workareas:CurrentWorkarea
        VAR number := IIF(IsNil(nRecordNumber), rdd:RecNo, (DWORD)nRecordNumber)
        IF number == 0 .AND. rdd IS IVfpHeaderLock VAR header
            RETURN header:HasExplicitHeaderLock .OR. (rdd IS IVfpBufferedDml VAR fox .AND. fox:HasSiblingLock(0, FALSE))
        ENDIF
        RETURN (LOGIC)DbRecordInfo(DBRI_LOCKED, nRecordNumber) .OR. ;
            (rdd IS IVfpBufferedDml VAR buffer .AND. buffer:HasSiblingLock(number, FALSE))
    }, FALSE, __FUNCTION__, 2)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/key/*" />
[FoxProFunction("KEY", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Key( CDXFileName, nIndexNumber, uArea) AS STRING CLIPPER
    RETURN FoxTagInfo.KeyText(FoxTagInfo.Info(DBOI_EXPRESSION, CDXFileName, nIndexNumber, uArea, __FUNCTION__))

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/mdx/*" />
[FoxProFunction("MDX", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Mdx( nIndexNumber , uArea) AS STRING CLIPPER
    RETURN _DoInArea(uArea, { => (String) DbOrderInfo(DBOI_INDEXNAME,NIL ,nIndexNumber) } , "",__FUNCTION__,2)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/ndx/*" />
[FoxProFunction("NDX", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Ndx( nIndexNumber , uArea ) AS STRING CLIPPER
    RETURN _DoInArea(uArea, { => (String) DbOrderInfo(DBOI_INDEXNAME,NIL ,nIndexNumber) } , "",__FUNCTION__,2)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/order/*" />
[FoxProFunction("ORDER", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Order( uArea, nPath) AS STRING CLIPPER
    IF IsNumeric(nPath)
        RETURN _DoInArea(uArea, { => (String) DbOrderInfo(DBOI_FULLPATH, 0) } , "",__FUNCTION__,1)
    ENDIF
    RETURN _DoInArea(uArea, { => (STRING) DbOrderInfo(DBOI_NAME, 0) } , "",__FUNCTION__,1)

/// <include file="VFPDocs.xml" path="Runtimefunctions/primary/*" />
[FoxProFunction("PRIMARY", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION Primary( nIndexNumber , uArea) AS LOGIC CLIPPER
    VAR uTag := FoxTagInfo.TagNumber(nIndexNumber, __FUNCTION__)
    RETURN _DoInArea(uArea, { => FoxTagInfo.TypeName(uTag) == "PRIMARY" } , FALSE,__FUNCTION__,2)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/relation/*" />
[FoxProFunction("RELATION", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Relation( nRelationNumber , uArea) AS STRING CLIPPER
    RETURN _DoInArea(uArea, { =>  DbRelation(nRelationNumber) } , "",__FUNCTION__,2)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/tag/*" />
[FoxProFunction("TAG", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Tag( CDXFileName, nTagNumber, uArea) AS STRING CLIPPER
    RETURN FoxTagInfo.Info(DBOI_NAME, CDXFileName, nTagNumber, uArea, __FUNCTION__)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/tagcount/*" />
[FoxProFunction("TAGCOUNT", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION TagCount( CDXFileName , uArea) AS LONG CLIPPER
    RETURN _DoInArea(uArea, { => (LONG) DbOrderInfo(DBOI_ORDERCOUNT, CDXFileName) } , 0,__FUNCTION__,2)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/bagcount/*" />
FUNCTION BagCount( uArea) AS LONG CLIPPER
    RETURN _DoInArea(uArea, { => (LONG) DbOrderInfo(DBOI_BAGCOUNT) } , 0,__FUNCTION__,1)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/tagno/*" />
[FoxProFunction("TAGNO", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION TagNo( IndexName , CDXFileName , uArea ) AS LONG CLIPPER
    RETURN _DoInArea(uArea, { => (LONG) DbOrderInfo(DBOI_NUMBER, CDXFileName, IndexName) } , 0,__FUNCTION__,3)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/target/*" />
[FoxProFunction("TARGET", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Target( nRelationshipNumber , uArea ) AS STRING CLIPPER
    RETURN _DoInArea(uArea, { =>
        LOCAL nArea AS DWORD
        nArea := DbRSelect(nRelationshipNumber)
        IF nArea != 0
            RETURN Alias(nArea)
        ENDIF
        RETURN ""
        } , "",__FUNCTION__,2)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/unique/*" />
[FoxProFunction("UNIQUE", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION Unique(uArea ) AS LOGIC CLIPPER
    RETURN _DoInArea(uArea, { => (LOGIC) DbOrderInfo(DBOI_UNIQUE , NIL, NIL) } , FALSE,__FUNCTION__,1)


INTERNAL FUNCTION _BufferField(rdd AS IRdd, field AS USUAL) AS INT
    IF IsNil(field)
        THROW DbTransactionManager.CreateError(1229u, "Too few arguments.")
    ENDIF
    IF IsString(field)
        VAR position := rdd:FieldIndex((STRING)field)
        IF position > 0
            RETURN position
        ENDIF
    ELSEIF IsNumeric(field)
        VAR position := (INT)Math.Truncate((REAL8)field)
        IF position >= -1 .AND. position <= rdd:FieldCount
            RETURN position
        ENDIF
    ENDIF
    THROW _BufferArgumentError()

/// <include file="VFPDocs.xml" path="Runtimefunctions/getfldstate/*" />
[FoxProFunction("GETFLDSTATE", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION GetFldState(uField, uArea) AS USUAL CLIPPER
    VAR nArea := _BufferArea(uArea)
    VAR nOldArea := RuntimeState.CurrentWorkarea
    RuntimeState.CurrentWorkarea := nArea
    TRY
        VAR rdd := RuntimeState.Workareas:GetRDD(nArea)
        VAR position := _BufferField(rdd, uField)
        IF Eof()
            RETURN DBNull.Value
        ENDIF
        VAR buffer := _RequireBuffer(nArea)
        IF position != -1
            RETURN buffer:FieldState(position, 0)
        ENDIF
        VAR count := rdd:FieldCount
        VAR sb := StringBuilder{count + 1}
        FOR VAR j := 0 TO count
            sb:Append(buffer:FieldState(j, 0))
        NEXT
        RETURN sb:ToString()
    FINALLY
        RuntimeState.CurrentWorkarea := nOldArea
    END TRY

/// <include file="VFPDocs.xml" path="Runtimefunctions/setfldstate/*" />
[FoxProFunction("SETFLDSTATE", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION SetFldState(uField, nFieldState, uArea) AS LOGIC CLIPPER
    IF IsNil(nFieldState)
        THROW DbTransactionManager.CreateError(1229u, "Too few arguments.")
    ENDIF
    IF !IsNumeric(nFieldState) .OR. nFieldState < 1 .OR. nFieldState >= 5
        THROW _BufferArgumentError()
    ENDIF
    VAR nState := (INT)Math.Truncate((REAL8)nFieldState)
    VAR nArea := _BufferArea(uArea)
    VAR nOldArea := RuntimeState.CurrentWorkarea
    RuntimeState.CurrentWorkarea := nArea
    TRY
        VAR position := _BufferField(RuntimeState.Workareas:GetRDD(nArea), uField)
        VAR buffer := _RequireBuffer(nArea)
        IF Eof()
            RETURN TRUE
        ENDIF
        IF (nState >= 3) != (buffer:FieldState(0, 0) >= 3)
            THROW _BufferArgumentError()
        ENDIF
        RETURN buffer:FieldState(position, nState) == nState
    FINALLY
        RuntimeState.CurrentWorkarea := nOldArea
    END TRY

/// <include file="VFPDocs.xml" path="Runtimefunctions/indexseek/*" />
[FoxProFunction("INDEXSEEK", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION IndexSeek( eExpression , lMovePointer , uArea, uIndex) AS LOGIC CLIPPER
    Default(REF lMovePointer, FALSE)
    VAR fox := RuntimeState.Dialect == XSharpDialect.FoxPro
    VAR nArea := IIF(fox, _BufferArea(uArea, FALSE, TRUE), _AreaFromParam(uArea))
    IF nArea == 0
        RETURN FALSE
    ENDIF

    VAR nOldArea := RuntimeState.CurrentWorkarea
    VAR lResult := FALSE
    RuntimeState.CurrentWorkarea := nArea
    TRY
        IF !Used()
            RETURN FALSE
        ENDIF
        VAR cOldOrder := ""
        VAR cOldBag := ""
        VAR lChangeOrder := FALSE
        VAR rdd := RuntimeState.Workareas:GetRDD(nArea)
        IF fox .AND. rdd IS IVfpBufferedDml VAR edits
            VAR move := _BufferFlag(lMovePointer)
            RETURN _SeekInOrder(eExpression, uIndex, NIL, NIL, edits, FALSE, move)
        ENDIF
        VAR probe := IIF(!lMovePointer .AND. rdd IS IVfpBuffering VAR buffer .AND. buffer:BufferMode > 1, ;
            rdd ASTYPE IVfpBufferAccess, NULL)
        LOCAL nOldRecno := 0 AS DWORD
        VAR lWasBof := FALSE
        VAR lWasEof := FALSE

        IF !lMovePointer
            nOldRecno := RecNo()
            lWasBof := Bof()
            lWasEof := Eof()
        ENDIF

        IF !IsNil(uIndex)
            cOldOrder := OrdName()
            cOldBag := OrdBagName()
            OrdSetFocus(uIndex)
            lChangeOrder := TRUE
        ENDIF

        TRY
            lResult := IIF(probe == NULL, DbSeek(eExpression), probe:ProbeIndex({ => DbSeek(eExpression) }))
        FINALLY
            IF lChangeOrder
                IF String.IsNullOrEmpty(cOldOrder)
                    OrdSetFocus(0)
                ELSE
                    OrdSetFocus(cOldOrder, cOldBag)
                ENDIF
            ENDIF
            IF !lMovePointer .AND. probe == NULL
                IF lWasBof
                    DbGoTop()
                    IF RecCount() > 0
                        DbSkip(-1)
                    ENDIF
                ELSEIF lWasEof
                    DbGoBottom()
                    IF RecCount() > 0
                        DbSkip(1)
                    ENDIF
                ELSE
                    DbGoto(nOldRecno)
                ENDIF
            ENDIF
        END TRY
    FINALLY
        RuntimeState.CurrentWorkarea := nOldArea
    END TRY

    RETURN lResult

/// Returns the workarea number for a uArea parameter
/// NIL = current
/// STRING = alias
/// NUMERIC = number
/// Returns 0 if not found / invalid
INTERNAL FUNCTION _AreaFromParam(uArea AS USUAL) AS DWORD
    IF IsNil(uArea)
        RETURN RuntimeState.CurrentWorkarea
    ELSEIF IsString(uArea)
        RETURN RuntimeState.Workareas:FindAlias((STRING) uArea)
    ELSEIF IsNumeric(uArea)
        RETURN (DWORD) uArea
    ENDIF

    RETURN 0

INTERNAL CLASS _WorkareaCargo
    EXPORT cursorProps AS Dictionary<CursorProperty, OBJECT>

    CONSTRUCTOR()
        cursorProps := Dictionary<CursorProperty, OBJECT>{}
    END CONSTRUCTOR
END CLASS

INTERNAL FUNCTION _GetWorkareaCargo(nArea AS DWORD) AS _WorkareaCargo
    VAR oCargo := RuntimeState.Workareas:GetCargo(nArea)
    IF oCargo IS _WorkareaCargo VAR cargo
        RETURN cargo
    ENDIF
    VAR newCargo := _WorkareaCargo{}
    RuntimeState.Workareas:SetCargo(nArea, newCargo)
    RETURN newCargo

INTERNAL STATIC CLASS _CursorPropDefaults
    INTERNAL STATIC _defaults AS Dictionary<CursorProperty, OBJECT>

    STATIC CONSTRUCTOR
        _defaults := Dictionary<CursorProperty, OBJECT>{}
        _defaults:Add(CursorProperty.Buffering, 1)
        _defaults:Add(CursorProperty.AllowSimultaneousFetch, FALSE)
        _defaults:Add(CursorProperty.AutoIncError, TRUE)
        _defaults:Add(CursorProperty.FetchMemo, TRUE)
        _defaults:Add(CursorProperty.FetchSize, 100)
        _defaults:Add(CursorProperty.MapBinary, FALSE)
        _defaults:Add(CursorProperty.MapVarchar, FALSE)
        _defaults:Add(CursorProperty.MaxRecords, -1)
        _defaults:Add(CursorProperty.Refresh, -2)
        _defaults:Add(CursorProperty.CompareMemo, TRUE)
        _defaults:Add(CursorProperty.FetchAsNeeded, FALSE)
        _defaults:Add(CursorProperty.Prepared, FALSE)
        _defaults:Add(CursorProperty.UpdateType, 1)
        _defaults:Add(CursorProperty.WhereType, 3)
        _defaults:Add(CursorProperty.UseMemoSize, 255)
        _defaults:Add(CursorProperty.BatchUpdateCount, 1)
    END CONSTRUCTOR

    INTERNAL STATIC METHOD Resolve(name AS STRING, session AS LOGIC) AS CursorProperty
        VAR number := GetCursorProperty(name)
        IF number < 0
            THROW DbTransactionManager.CreateError(1470u, "Incorrect property name.")
        ENDIF
        VAR prop := (CursorProperty)number
        IF session .AND. !_defaults:ContainsKey(prop)
            THROW DbTransactionManager.CreateError(1473u, "Environment-level property is invalid.")
        ENDIF
        RETURN prop

    INTERNAL STATIC METHOD CheckLocal(prop AS CursorProperty, writing AS LOGIC) AS VOID
        SWITCH prop
        CASE CursorProperty.Buffering
        CASE CursorProperty.AutoIncError
        CASE CursorProperty.Refresh
        CASE CursorProperty.KeyFieldList
            RETURN
        CASE CursorProperty.SourceName
        CASE CursorProperty.SourceType
        CASE CursorProperty.Database
            IF writing
                THROW DbTransactionManager.CreateError(1533u, "Property is read-only.")
            ENDIF
        CASE CursorProperty.ADOBookmark
        CASE CursorProperty.ADOCodePage
        CASE CursorProperty.ADORecordset
        CASE CursorProperty.AllowSimultaneousFetch
        CASE CursorProperty.ConnectHandle
        CASE CursorProperty.ConnectName
            THROW DbTransactionManager.CreateError(1467u, "Property is invalid for local cursors.")
        OTHERWISE
            THROW DbTransactionManager.CreateError(1468u, "Property is invalid for local tables.")
        END SWITCH
        RETURN

    INTERNAL STATIC METHOD KeyFields(names AS STRING) AS STRING
        IF String.IsNullOrWhiteSpace(names)
            RETURN ""
        ENDIF
        VAR fields := SortedSet<INT>{}
        FOREACH VAR name IN names:Split(<CHAR>{c',', c' '}, StringSplitOptions.RemoveEmptyEntries)
            VAR position := (INT)FieldPos(name)
            IF position == 0
                THROW DbTransactionManager.CreateError(1479u, "Invalid update column name: " + name)
            ENDIF
            fields:Add(position)
        NEXT
        VAR result := StringBuilder{}
        FOREACH VAR position IN fields
            IF result:Length != 0
                result:Append(c',')
            ENDIF
            result:Append(((STRING)FieldName((DWORD)position)):ToLowerInvariant())
        NEXT
        RETURN result:ToString()

    INTERNAL STATIC METHOD AutoIncError(setting AS USUAL, session AS LOGIC) AS LOGIC
        IF IsNumeric(setting)
            // VFP stores a single flag bit per work area and a Boolean at session level.
            VAR number := (INT)Math.Truncate((REAL8)setting)
            RETURN IIF(session, number != 0, (number & 1) != 0)
        ELSEIF IsString(setting)
            RETURN IIF(session, !String.Equals((STRING)setting, "OFF", StringComparison.OrdinalIgnoreCase), ;
                String.Equals((STRING)setting, "ON", StringComparison.OrdinalIgnoreCase))
        ENDIF
        RETURN IsLogic(setting) .AND. (LOGIC)setting

    INTERNAL STATIC METHOD GetDefault(prop AS CursorProperty) AS OBJECT
        IF RuntimeState.DataSession != NULL .AND. ;
           RuntimeState.DataSession:TryGetCursorPropertyDefault(prop, OUT VAR sessionVal)
            RETURN sessionVal
        ENDIF
        IF _defaults:TryGetValue(prop, OUT VAR result)
            RETURN result
        ENDIF
        RETURN NIL
    END METHOD

    INTERNAL STATIC METHOD SetDefault(prop AS CursorProperty, oValue AS OBJECT) AS VOID
        IF RuntimeState.DataSession != NULL
            RuntimeState.DataSession:SetCursorPropertyDefault(prop, oValue)
        ENDIF
        RETURN
    END METHOD
END CLASS

INTERNAL FUNCTION _GetCursorProp(nArea AS DWORD, prop AS CursorProperty) AS OBJECT
    VAR cargo := _GetWorkareaCargo(nArea)
    IF cargo:cursorProps:TryGetValue(prop, OUT VAR result)
        RETURN result
    ENDIF

    RETURN _CursorPropDefaults.GetDefault(prop)

INTERNAL FUNCTION _SetCursorProp(nArea AS DWORD, prop AS CursorProperty, oValue AS OBJECT) AS VOID
    LOCAL cargo AS _WorkareaCargo
    cargo := _GetWorkareaCargo(nArea)
    cargo:cursorProps[prop] := oValue


/// <include file="VFPDocs.xml" path="Runtimefunctions/cursorsetprop/*" />
[FoxProFunction("CURSORSETPROP", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION CursorSetProp(cProperty, eExpression, uArea) AS LOGIC CLIPPER
    IF !IsString(cProperty)
        RETURN FALSE
    ENDIF
    VAR lSessionDefault := IsNumeric(uArea) .AND. (INT)uArea == 0
    VAR prop := _CursorPropDefaults.Resolve((STRING)cProperty, lSessionDefault)
    IF PCount() > 1 .AND. IsNil(eExpression)
        THROW _BufferArgumentError()
    ENDIF
    VAR reset := PCount() == 1 .OR. IsNull(eExpression)
    LOCAL nBuff := 0 AS INT
    IF prop == CursorProperty.Buffering
        IF reset .OR. (IsLogic(eExpression) .AND. (LOGIC)eExpression)
            eExpression := 1
        ENDIF
        IF !IsNumeric(eExpression) .OR. eExpression < 1 .OR. eExpression >= 6
            THROW DbTransactionManager.CreateError(1469u, "Property value is out of bounds.")
        ENDIF
        nBuff := (INT)Math.Truncate((REAL8)eExpression)
        eExpression := nBuff
    ELSEIF reset .AND. prop == CursorProperty.AutoIncError
        eExpression := FALSE
    ELSEIF reset .AND. _CursorPropDefaults._defaults:TryGetValue(prop, OUT VAR initial)
        eExpression := initial
    ENDIF
    IF lSessionDefault
        IF prop == CursorProperty.AutoIncError
            RuntimeState.SetValue<LOGIC>(Set.AutoIncError, _CursorPropDefaults.AutoIncError(eExpression, TRUE))
        ENDIF
        _CursorPropDefaults.SetDefault(prop, eExpression)
        RETURN TRUE
    ENDIF
    VAR nArea := IIF(prop == CursorProperty.Buffering, _BufferArea(uArea, TRUE), _AreaFromParam(uArea))
    IF nArea == 0
        RETURN FALSE
    ENDIF
    VAR nOldArea := RuntimeState.CurrentWorkarea
    RuntimeState.CurrentWorkarea := nArea
    TRY
        IF !Used()
            RETURN FALSE
        ENDIF
        IF RuntimeState.Workareas:GetRDD(nArea) IS IVfpBuffering
            _CursorPropDefaults.CheckLocal(prop, TRUE)
        ENDIF
        SWITCH prop
        CASE CursorProperty.Buffering
            IF !(RuntimeState.Workareas:GetRDD(nArea) IS IVfpBuffering VAR buffer)
                RETURN FALSE
            ENDIF
            IF nBuff > 1 .AND. !RuntimeState.GetValue<LOGIC>(Set.MultiLocks)
                THROW DbTransactionManager.CreateError(1589u, "Table or row buffering requires SET MULTILOCKS ON.")
            ENDIF
            RuntimeState.LastRddError := NULL
            IF buffer:SetBufferMode(nBuff)
                RETURN TRUE
            ENDIF
            IF RuntimeState.LastRddError != NULL
                THROW RuntimeState.LastRddError
            ENDIF
            RETURN FALSE
        CASE CursorProperty.AutoIncError
            IF RuntimeState.Workareas:GetRDD(nArea) IS IVfpAutoIncrement VAR generated
                generated:AutoIncError := _CursorPropDefaults.AutoIncError(eExpression, FALSE)
                RETURN TRUE
            ENDIF
            eExpression := (IsLogic(eExpression) .AND. (LOGIC)eExpression) .OR. (IsNumeric(eExpression) .AND. eExpression == 1)
        CASE CursorProperty.Refresh
            IF !IsNumeric(eExpression) .OR. eExpression < -2 .OR. eExpression > 3600 .OR. ;
                    (eExpression < 0 .AND. eExpression != -1 .AND. eExpression != -2)
                THROW DbTransactionManager.CreateError(1469u, "Property value is out of bounds.")
            ENDIF
        CASE CursorProperty.KeyFieldList
            IF !reset .AND. !IsString(eExpression)
                THROW DbTransactionManager.CreateError(1469u, "Property value is out of bounds.")
            ENDIF
            eExpression := _CursorPropDefaults.KeyFields(IIF(reset, "", (STRING)eExpression))
        END SWITCH
        _SetCursorProp(nArea, prop, eExpression)
        RETURN TRUE
    FINALLY
        RuntimeState.CurrentWorkarea := nOldArea
    END TRY

/// <include file="VFPDocs.xml" path="Runtimefunctions/cursorgetprop/*" />
[FoxProFunction("CURSORGETPROP", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION CursorGetProp(cProperty, uArea) AS USUAL CLIPPER
    IF !IsString(cProperty)
        RETURN NIL
    ENDIF
    VAR lSessionDefault := IsNumeric(uArea) .AND. (INT)uArea == 0
    VAR prop := _CursorPropDefaults.Resolve((STRING)cProperty, lSessionDefault)
    IF lSessionDefault
        IF prop == CursorProperty.AutoIncError
            RETURN RuntimeState.GetValue<LOGIC>(Set.AutoIncError)
        ENDIF
        RETURN _CursorPropDefaults.GetDefault(prop)
    ENDIF
    VAR nArea := IIF(prop == CursorProperty.Buffering, _BufferArea(uArea, TRUE), _AreaFromParam(uArea))
    IF nArea == 0
        RETURN FALSE
    ENDIF
    VAR nOldArea := RuntimeState.CurrentWorkarea
    RuntimeState.CurrentWorkarea := nArea
    TRY
        IF !Used()
            RETURN FALSE
        ENDIF
        IF RuntimeState.Workareas:GetRDD(nArea) IS IVfpBuffering
            _CursorPropDefaults.CheckLocal(prop, FALSE)
        ENDIF
        SWITCH prop
        CASE CursorProperty.Buffering
            IF RuntimeState.Workareas:GetRDD(nArea) IS IVfpBuffering VAR buffer
                RETURN buffer:BufferMode
            ENDIF
            RETURN 1
        CASE CursorProperty.AutoIncError
            IF RuntimeState.Workareas:GetRDD(nArea) IS IVfpAutoIncrement VAR generated
                RETURN generated:AutoIncError
            ENDIF
            RETURN _GetCursorProp(nArea, prop)
        CASE CursorProperty.SourceType
            RETURN 3
        CASE CursorProperty.SourceName
            RETURN DbInfo(DBI_FULLPATH)
        CASE CursorProperty.Database
            VAR oRdd := RuntimeState.Workareas:GetRDD(nArea)
            IF oRdd IS IDbCatalogLink VAR link
                RETURN link:CatalogName ?? ""
            ENDIF
            RETURN ""
        CASE CursorProperty.SQL
            RETURN ""
        CASE CursorProperty.ConnectHandle
            RETURN 0
        CASE CursorProperty.ConnectName
            RETURN ""
        CASE CursorProperty.Tables
            RETURN ""
        CASE CursorProperty.KeyFieldList
            RETURN IIF(_GetWorkareaCargo(nArea):cursorProps:TryGetValue(prop, OUT VAR names), names, "")
        CASE CursorProperty.UpdatableFieldList
            RETURN ""
        CASE CursorProperty.UpdateNameList
            RETURN ""
        CASE CursorProperty.ParameterList
            RETURN ""
        CASE CursorProperty.RecordsFetched
            RETURN -1
        CASE CursorProperty.FetchIsComplete
            RETURN TRUE
        CASE CursorProperty.ADOBookmark
            RETURN NIL
        CASE CursorProperty.ADOCodePage
            RETURN 0
        CASE CursorProperty.ADORecordset
            RETURN NIL
        OTHERWISE
            RETURN _GetCursorProp(nArea, prop)
        END SWITCH
    FINALLY
        RuntimeState.CurrentWorkarea := nOldArea
    END TRY

/// <include file="VFPDocs.xml" path="Runtimefunctions/keymatch/*" />
[FoxProFunction("KEYMATCH", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION KeyMatch(eIndexKey , nIndexNumber , uArea)  AS LOGIC CLIPPER
    IF RuntimeState.Dialect == XSharpDialect.FoxPro
        VAR area := _BufferArea(uArea, FALSE, TRUE)
        IF RuntimeState.Workareas:GetRDD(area) IS IVfpBufferedDml VAR edits
            VAR previous := RuntimeState.CurrentWorkarea
            RuntimeState.CurrentWorkarea := area
            TRY
                RETURN _SeekInOrder(eIndexKey, nIndexNumber, NIL, NIL, edits, TRUE, FALSE)
            FINALLY
                RuntimeState.CurrentWorkarea := previous
            END TRY
        ENDIF
    ENDIF
    RETURN _DoInArea(uArea, { =>
        IF RuntimeState.Workareas:CurrentWorkarea IS IVfpBufferedDml VAR buffer .AND. buffer:BufferMode > 1
            RETURN buffer:KeyMatch({ => DbSeekFox(eIndexKey, nIndexNumber) })
        ENDIF
        VAR nOldRec := RecNo()
        VAR cOldOrder := ""
        VAR cOldBag := ""
        VAR lChangeOrder := FALSE
        VAR lResult := FALSE

        IF !IsNil(nIndexNumber)
            cOldOrder := OrdName()
            cOldBag := OrdBagName()
            OrdSetFocus(nIndexNumber)
            lChangeOrder := TRUE
        ENDIF

        TRY
            DbSeek(eIndexKey)
            lResult := Found()
        FINALLY
            IF lChangeOrder
                IF String.IsNullOrEmpty(cOldOrder)
                    OrdSetFocus(0)
                ELSE
                    OrdSetFocus(cOldOrder, cOldBag)
                ENDIF
            ENDIF
            DbGoto(nOldRec)
        END TRY

        RETURN lResult
    }, false, __FUNCTION__, 3)
END FUNCTION

/// <include file="VFPDocs.xml" path="Runtimefunctions/lookup/*" />
[FoxProFunction("LOOKUP", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION Lookup( ReturnField, eSearchExpression, SearchedField , cTagName) AS USUAL CLIPPER
    IF !IsNil(cTagName)
        OrdSetFocus(cTagName)
    ENDIF

    DbSeek(eSearchExpression)

    IF Found()
        IF IsString(ReturnField)
            RETURN FieldGet(FieldPos(ReturnField))
        ELSEIF IsNumeric(ReturnField)
            RETURN FieldGet((DWORD)ReturnField)
        ENDIF
    ENDIF

    RETURN NIL
END FUNCTION

/// <include file="VFPDocs.xml" path="Runtimefunctions/ataginfo/*" />
[FoxArrayInputParameter(1)];
[FoxProFunction("ATAGINFO", FoxFunctionCategory.Database, FoxEngine.WorkArea, ;
    FoxFunctionStatus.Partial, FoxCriticality.High, ;
    "BINARY tags are reported as REGULAR")];
FUNCTION ATagInfo (ArrayName AS USUAL, cCDXName := NIL AS USUAL, uArea := NIL AS USUAL) AS INT
    LOCAL aFoxArray AS __FoxArray
    LOCAL nArea AS DWORD
    LOCAL cBag AS STRING
    IF ArrayName IS __FoxArray VAR aFox
        aFoxArray := aFox
    ELSE
        VAR cMessage := __VfpStr(VFPErrors.VFP_VARIABLE_NOT_ARRAY, nameof(ArrayName))
        THROW ArgumentException{cMessage}
    ENDIF

    cBag := IIF(IsString(cCDXName), (STRING) cCDXName, "")
    nArea := _AreaFromParam(uArea)
    IF nArea == 0 .OR. !(nArea)->(Used())
        RETURN 0
    ENDIF

    RETURN (nArea)->(FoxTagInfo.Fill(aFoxArray, cBag))

/// <summary>Builds the ATAGINFO() array for the current work area.</summary>
INTERNAL STATIC CLASS FoxTagInfo
    INTERNAL CONST Columns := 6 AS DWORD

    INTERNAL STATIC METHOD Fill(aResult AS __FoxArray, cBagFilter as STRING) AS INT
        LOCAL nTags AS LONG
        LOCAL nRow AS INT
        LOCAL cFilter AS STRING
        nTags := (LONG) DbOrderInfo(DBOI_ORDERCOUNT)
        IF nTags == 0
            RETURN 0
        ENDIF
        VAR fullPath := !String.IsNullOrEmpty(cBagFilter) .AND. !String.IsNullOrEmpty(System.IO.Path.GetDirectoryName(cBagFilter))
        cFilter := BagKey(cBagFilter, fullPath)
        // Tag names can repeat across bags. Keep the global order number throughout.
        VAR aTags := List<INT>{nTags}
        FOR VAR i := 1 TO nTags
            IF cFilter:Length > 0 .AND. BagKey(Text(DbOrderInfo(DBOI_FULLPATH, NIL, i)), fullPath) != cFilter
                LOOP
            ENDIF
            aTags:Add(i)
        NEXT
        IF aTags:Count == 0
            RETURN 0
        ENDIF
        aResult:ReDim((DWORD) aTags:Count, Columns)
        nRow := 1
        FOREACH tag AS INT IN aTags
            aResult[nRow, 1] := Text(DbOrderInfo(DBOI_NAME, NIL, tag)):ToUpper()
            aResult[nRow, 2] := TypeName(tag)
            aResult[nRow, 3] := KeyText(Text(DbOrderInfo(DBOI_EXPRESSION, NIL, tag)))
            aResult[nRow, 4] := Text(DbOrderInfo(DBOI_CONDITION, NIL, tag))
            aResult[nRow, 5] := IIF((LOGIC) DbOrderInfo(DBOI_ISDESC, NIL, tag), "DESCENDING", "ASCENDING")
            aResult[nRow, 6] := Collation(tag)
            nRow++
        NEXT
        RETURN aTags:Count

    // uTag is a tag name, a tag number, or NIL for the controlling tag
    INTERNAL STATIC METHOD TypeName(uTag AS USUAL) AS STRING
        IF (LOGIC)DbOrderInfo(XSharp.RDD.Enums.DbOrder_Info.DBOI_PRIMARY, NIL, uTag)
            RETURN "PRIMARY"
        ENDIF
        IF (LOGIC)DbOrderInfo(XSharp.RDD.Enums.DbOrder_Info.DBOI_CANDIDATE, NIL, uTag)
            RETURN "CANDIDATE"
        ENDIF
        IF (LOGIC) DbOrderInfo(DBOI_UNIQUE, NIL, uTag)
            RETURN "UNIQUE"
        ENDIF

        RETURN "REGULAR"

    // VFP gives an error for a number below 1, but not for one above the last tag
    INTERNAL STATIC METHOD TagNumber(nIndexNumber AS USUAL, cFunction AS STRING, lRequired := FALSE AS LOGIC) AS USUAL
        IF IsNil(nIndexNumber) .AND. !lRequired
            RETURN NIL
        ENDIF
        IF !IsNumeric(nIndexNumber)
            THROW Error.ArgumentError(cFunction, nameof(nIndexNumber), ;
                __VfpStr(VFPErrors.VFP_INVALID_PARAMETER, nameof(nIndexNumber), "'NUMERIC'"), 1, <OBJECT>{nIndexNumber})
        ENDIF
        VAR nTag := (LONG) Integer(nIndexNumber)
        IF nTag < 1
            THROW Error.ArgumentError(cFunction, nameof(nIndexNumber), ;
                __VfpStr(VFPErrors.VFP_ATTRIBUTE_OUT_OF_RANGE, nameof(nIndexNumber)), 1, <OBJECT>{nIndexNumber})
        ENDIF
        RETURN nTag

    // Shared by TAG() and KEY(). The CDX name is optional: TAG(nTagNumber [, uArea]) is the usual call
    INTERNAL STATIC METHOD Info(nInfo AS LONG, uBag AS USUAL, uNumber AS USUAL, uArea AS USUAL, cFunction AS STRING) AS STRING
        LOCAL nAreaArg := 3 AS DWORD
        IF IsNumeric(uBag)
            uArea := uNumber
            uNumber := uBag
            uBag := NIL
            nAreaArg := 2
        ENDIF
        IF IsNil(uBag)
            VAR uTag := TagNumber(uNumber, cFunction)
            RETURN _DoInArea(uArea, { => Text(DbOrderInfo(nInfo, NIL, uTag)) } , "",cFunction,nAreaArg)
        ENDIF
        // With a CDX name the tag number is required, and counts the tags of that CDX only
        VAR nTag := (INT) TagNumber(uNumber, cFunction, TRUE)
        RETURN _DoInArea(uArea, { => InfoInBag(nInfo, (STRING) uBag, nTag) } , "",cFunction,nAreaArg)

    // The RDD counts a tag number over all the open index files, even when it gets a bag name
    PRIVATE STATIC METHOD InfoInBag(nInfo AS LONG, cBag AS STRING, nTag AS INT) AS STRING
        VAR fullPath := !String.IsNullOrEmpty(cBag) .AND. !String.IsNullOrEmpty(System.IO.Path.GetDirectoryName(cBag))
        VAR cFilter := BagKey(cBag, fullPath)
        VAR nTags := (LONG) DbOrderInfo(DBOI_ORDERCOUNT)
        FOR VAR i := 1 TO nTags
            // An empty name counts the tags of all the open index files
            IF cFilter:Length == 0 .OR. BagKey(Text(DbOrderInfo(DBOI_FULLPATH, NIL, i)), fullPath) == cFilter
                nTag--
                IF nTag == 0
                    RETURN Text(DbOrderInfo(nInfo, NIL, i))
                ENDIF
            ENDIF
        NEXT
        RETURN ""

    // VFP returns a key expression in upper case, except for the string literals in it
    INTERNAL STATIC METHOD KeyText(cExpression AS STRING) AS STRING
        VAR sb := System.Text.StringBuilder{cExpression:Length}
        LOCAL cEnd := c'\0' AS CHAR
        FOREACH ch AS CHAR IN cExpression
            IF cEnd != c'\0'
                IF ch == cEnd
                    cEnd := c'\0'
                ENDIF
                sb:Append(ch)
            ELSE
                IF ch == c'"' .OR. ch == c''''
                    cEnd := ch
                ELSEIF ch == c'['
                    cEnd := c']'
                ENDIF
                sb:Append(Char.ToUpper(ch))
            ENDIF
        NEXT
        RETURN sb:ToString()

    INTERNAL STATIC METHOD Collation(tag AS INT) AS STRING
        VAR cName := Text(DbOrderInfo(DBOI_COLLATION, NIL, tag))
        RETURN IIF(cName:Length == 0, "MACHINE", cName:ToUpper())

    PRIVATE STATIC METHOD BagKey(cFile AS STRING, fullPath AS LOGIC) AS STRING
        IF String.IsNullOrEmpty(cFile)
            RETURN ""
        ENDIF
        IF fullPath
            RETURN System.IO.Path.ChangeExtension(System.IO.Path.GetFullPath(cFile), NULL):ToUpper()
        ENDIF

        RETURN System.IO.Path.GetFileNameWithoutExtension(cFile):ToUpper()

    INTERNAL STATIC METHOD Text(uValue AS USUAL) AS STRING
        RETURN IIF(IsString(uValue), (STRING)uValue, "")
END CLASS
