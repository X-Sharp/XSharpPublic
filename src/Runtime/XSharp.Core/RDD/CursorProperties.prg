//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System.Collections.Generic
USING System.Reflection

/// <include file="XSharp.Core.Docs.xml" path="doc/CursorProperty/*" />
enum XSharp.RDD.CursorProperty
    member ADOBookmark
    member ADOCodePage
    member ADORecordset
    member AllowSimultaneousFetch
    member AutoIncError
    member BatchUpdateCount
    member Buffering
    member CompareMemo
    member ConnectHandle
    member ConnectName
    member Database
    member FetchAsNeeded
    member FetchIsComplete
    member FetchMemo
    member FetchSize
    member KeyFieldList
    member MapBinary
    member MapVarchar
    member MaxRecords
    member ParameterList
    member Prepared
    member RecordsFetched
    member Refresh
    member SendUpdates
    member SourceName
    member SourceType
    member SQL
    member Tables
    member UpdatableFieldList
    member UpdateNameList
    member UpdateType
    member UseMemoSize
    member WhereType
END ENUM

INTERNAL STATIC CLASS CursorPropertyLookup
    INTERNAL STATIC INITONLY Map AS Dictionary<STRING, LONG>
    STATIC CONSTRUCTOR()
        Map := Dictionary<STRING, LONG>{StringComparer.OrdinalIgnoreCase}
        VAR values := System.Enum.GetValues(typeof(XSharp.RDD.CursorProperty))
        FOREACH VAR enumvalue IN values
            VAR name := System.Enum.GetName(typeof(XSharp.RDD.CursorProperty), enumvalue)
            Map[name] := (LONG) enumvalue
        NEXT
        RETURN
END CLASS

FUNCTION GetCursorProperty(propertyName as STRING) AS LONG
    IF String.IsNullOrEmpty(propertyName)
        RETURN -1
    ENDIF
    IF CursorPropertyLookup.Map:TryGetValue(propertyName, OUT VAR prop)
        RETURN prop
    ENDIF
    RETURN -1


