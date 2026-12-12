USING System.Collections.Generic

/// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty/*" />
ENUM XSharp.RDD.SQLProperty
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.Asynchronous/*" />
    member Asynchronous
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.BatchMode/*" />
    member BatchMode
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.ConnectBusy/*" />
    member ConnectBusy
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.ConnectString/*" />
    member ConnectString
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.ConnectTimeOut/*" />
    member ConnectTimeOut
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.DataSource/*" />
    member DataSource
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.DisconnectRollback/*" />
    MEMBER DisconnectRollback
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.DispLogin/*" />
    member DispLogin
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.DispWarnings/*" />
    member DispWarnings
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.IdleTimeout/*" />
    member IdleTimeout
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.NativeCommand/*" />
    member NativeCommand
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.ODBChdbc/*" />
    member ODBChdbc
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.ODBChstmt/*" />
    member ODBChstmt
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.PacketSize/*" />
    member PacketSize
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.Password/*" />
    member Password
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.QueryTimeOut/*" />
    member QueryTimeOut
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.Shared/*" />
    member Shared
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.Transactions/*" />
    member Transactions
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.UserId/*" />
    member UserId
    /// <include file="XSharp.Core.Docs.xml" path="doc/SQLProperty.WaitTime/*" />
    member WaitTime

END ENUM

INTERNAL STATIC CLASS SqlPropertyLookup
    INTERNAL STATIC INITONLY Map AS Dictionary<STRING, LONG>
    STATIC CONSTRUCTOR()
        Map := Dictionary<STRING, LONG>{StringComparer.OrdinalIgnoreCase}
        VAR values := System.Enum.GetValues(typeof(XSharp.RDD.SQLProperty))
        FOREACH VAR enumvalue IN values
            VAR name := System.Enum.GetName(typeof(XSharp.RDD.SQLProperty), enumvalue)
            Map[name] := (LONG) enumvalue
        NEXT
        RETURN
END CLASS

FUNCTION GetSQLProperty(propertyName as STRING) AS LONG
    IF String.IsNullOrEmpty(propertyName)
        RETURN -1
    ENDIF
    IF SqlPropertyLookup.Map:TryGetValue(propertyName, OUT VAR result)
        RETURN result
    ENDIF
    RETURN -1
