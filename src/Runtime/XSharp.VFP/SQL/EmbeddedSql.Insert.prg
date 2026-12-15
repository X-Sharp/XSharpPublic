//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data.Sql
USING XSharp.Internal
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING System.Collections.Generic
USING System.Linq

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlInsertMemVar(sTable AS STRING) AS LOGIC
    USING VAR previousTally := SqlDmlTally.Capture()
    RETURN SqlEngine.InsertNamedRow(sTable, NULL, TRUE)

FUNCTION __SqlInsertFromObject(sTable AS STRING, oValues AS OBJECT) AS LOGIC
    USING VAR previousTally := SqlDmlTally.Capture()
    IF oValues IS XSharp.VFP.Empty VAR emptyValue
        RETURN SqlEngine.InsertNamedRow(sTable, oValues, FALSE, { target, values =>
            FOREACH VAR prop IN emptyValue:Properties
                VAR pos := target:FieldIndex(prop:Name)
                IF pos > 0
                    values[pos] := prop:Value
                ENDIF
            NEXT
        })
    ENDIF
    RETURN SqlEngine.InsertNamedRow(sTable, oValues, FALSE)

FUNCTION __SqlInsertFromArray(sTable AS STRING, aValues AS ARRAY) AS LOGIC
    LOCAL tally := -1 AS LONG
    TRY
        IF aValues IS __FoxArray VAR matrix .AND. matrix:MultiDimensional
            RETURN SqlEngine.InsertArray(sTable, aValues, REF tally, matrix:Rows, matrix:Columns, ;
                { row, col => matrix[row, col] })
        ENDIF
        RETURN SqlEngine.InsertArray(sTable, aValues, REF tally, 0, 0, NULL, ;
            { => Error{__VfpStr(VFPErrors.VFP_MULTI_DIM_EXPECTED, nameof(aValues))} })
    FINALLY
        IF tally >= 0
            _TALLY := tally
        ENDIF
    END TRY

FUNCTION __SqlInsertValues(sTable AS STRING, aFields AS ARRAY, aValues AS ARRAY) AS LOGIC
    USING VAR previousTally := SqlDmlTally.Capture()
    RETURN SqlEngine.InsertValues(sTable, FoxEmbeddedSQL.InsertFieldNames(aFields), aValues:_internalList)

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlInsertFromSQL(cUdc AS STRING, sTable AS STRING, aFields AS ARRAY, sSelect AS STRING) AS LOGIC
    VAR previous := _TALLY
    LOCAL tally := -1 AS LONG
    TRY
        RETURN SqlEngine.InsertSelect(sTable, FoxEmbeddedSQL.InsertFieldNames(aFields), sSelect, REF tally)
    FINALLY
        _TALLY := IIF(tally >= 0, tally, previous)
    END TRY

BEGIN NAMESPACE XSharp.VFP

PARTIAL STATIC CLASS FoxEmbeddedSQL

    INTERNAL STATIC METHOD InsertFieldNames(fields AS ARRAY) AS STRING[]
        VAR count := (INT)ALen(fields)
        IF count == 0
            RETURN NULL
        ENDIF
        VAR names := STRING[]{count}
        FOR VAR pos := 1 TO count
            names[pos] := (STRING)fields[pos]
        NEXT
        RETURN names

    STATIC METHOD TryGetInsertMemVar(field AS RddFieldInfo, value OUT USUAL) AS LOGIC
        RETURN SqlEngine.TryGetInsertMemVar(field, OUT value)
END CLASS

END NAMESPACE
