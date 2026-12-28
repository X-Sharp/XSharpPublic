//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

// This collector receives projected rows from a joined SELECT. Scalar cardinality
// is checked only after all qualifying expressions have been evaluated.
INTERNAL STRUCTURE SqlSubqueryCollector
    INTERNAL ExistsOnly AS LOGIC
    PRIVATE _first AS USUAL
    PRIVATE _values AS SqlScalarRows

    INTERNAL CONSTRUCTOR(execution AS SqlSubqueryCursorExecution)
        SELF:ExistsOnly := execution != NULL .AND. execution:Kind == SqlInMemorySubqueryKind.Exists
        SELF:_first := NULL
        SELF:_values := IIF(execution != NULL .AND. execution:Kind == SqlInMemorySubqueryKind.ValueList, ;
            SqlScalarRows{}, NULL)

    INTERNAL STATIC METHOD Normalize(value AS USUAL) AS USUAL
        RETURN IIF(IsNil(value) .OR. value:IsNull, SqlValue.NullValue, value)

    INTERNAL METHOD Add(value AS USUAL, count AS DWORD) AS VOID
        IF SELF:_values != NULL
            SELF:_values:Add(Normalize(value))
        ELSEIF count == 0
            SELF:_first := Normalize(value)
        ENDIF
        RETURN

    INTERNAL METHOD Complete(execution AS SqlSubqueryCursorExecution, output AS SqlSelectOutputPlan, count AS DWORD) AS VOID
        VAR result := execution:Result
        IF SELF:ExistsOnly
            result:HasRows := FALSE
        ELSEIF SELF:_values != NULL
            result:Values := SELF:_values
            SELF:_values := NULL
        ELSE
            IF count > 1
                THROW SqlErrors.MultipleScalarRows()
            ENDIF
            result:Value := SELF:_first
            result:ResultFieldDefinition := output:Writer:Schema:FieldList[1]
        ENDIF
        RETURN

    INTERNAL METHOD Dispose() AS VOID
        SELF:_values?:Dispose()
        RETURN
END STRUCTURE

END NAMESPACE
