// Licensed under the Apache License, Version 2.0.
BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlValue
    INTERNAL STATIC METHOD IsTextType(kind AS DWORD) AS LOGIC
        RETURN kind == __UsualType.String .OR. kind == __UsualType.Memo

    INTERNAL STATIC METHOD IsUnknown(value AS USUAL) AS LOGIC
        RETURN IsNil(value) .OR. value:IsNull

    // The ordinary USUAL constructor maps DBNull to NIL outside FoxPro.
    INTERNAL STATIC PROPERTY NullValue AS USUAL GET USUAL{__UsualType.Null, TRUE}

    INTERNAL STATIC METHOD FromField(value AS OBJECT) AS USUAL
        IF value == DBNull.Value
            RETURN NullValue
        ENDIF
        RETURN USUAL{value}
END CLASS
END NAMESPACE
