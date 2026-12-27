//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

/// <summary>
/// Runtime-only outer-join and work-area snapshot state kept outside parsed
/// FoxSelectContext ASTs so parsed query trees remain immutable across runs.
/// </summary>
INTERNAL CLASS SqlOuterJoinRuntimeState
    INTERNAL OuterJoinRows AS ISqlSelectRowSource
    INTERNAL DirectFieldScope AS SqlAliasScope
    INTERNAL NullExtendedTables AS Dictionary<STRING,LOGIC>
    INTERNAL WorkAreaRecordSnapshot AS Dictionary<STRING,LONG>

    INTERNAL METHOD SetNullExtended(tableName AS STRING, isNull AS LOGIC) AS VOID
        IF SELF:NullExtendedTables != NULL .AND. !String.IsNullOrEmpty(tableName) .AND. ;
           SELF:NullExtendedTables:ContainsKey(tableName)
            SELF:NullExtendedTables[tableName] := isNull
        ENDIF
        RETURN

    INTERNAL METHOD IsNullExtended(tableName AS STRING) AS LOGIC
        RETURN SELF:NullExtendedTables != NULL .AND. !String.IsNullOrEmpty(tableName) .AND. ;
               SELF:NullExtendedTables:TryGetValue(tableName, OUT VAR isNull) .AND. isNull

    INTERNAL METHOD ResetNullState(tables AS IList<STRING>) AS VOID
        IF SELF:NullExtendedTables == NULL .OR. SELF:NullExtendedTables:Count == 0
            RETURN
        ENDIF
        // A correlated join must preserve NULLs inherited from its enclosing query.
        FOREACH VAR tableName IN tables
            SELF:SetNullExtended(tableName, FALSE)
        NEXT
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    INTERNAL STATIC METHOD CreateOuterJoinRuntimeState(source AS FoxSelectContext, ;
        preservedSourceIndex AS INT, workAreaSnapshot AS Dictionary<STRING,LONG>, ;
        inheritedNullTables := NULL AS Dictionary<STRING,LOGIC>) AS SqlOuterJoinRuntimeState
        IF source:Joins:Count != source:TableList:Count - 1
            THROW Error{"Outer joins require an ordered FROM source list"}
        ENDIF

        VAR runtimeState := SqlOuterJoinRuntimeState{}
        runtimeState:WorkAreaRecordSnapshot := workAreaSnapshot

        LOCAL nullableSources := SqlJoinTreeAnalysis.NullableSources(source) AS LOGIC[]
        LOCAL nullTables := NULL AS Dictionary<STRING,LOGIC>
        IF inheritedNullTables != NULL .AND. inheritedNullTables:Count > 0
            nullTables := Dictionary<STRING,LOGIC>{inheritedNullTables, StringComparer.OrdinalIgnoreCase}
        ENDIF
        FOR LOCAL sourceIndex := 0 AS INT TO source:TableList:Count - 1
            IF !nullableSources[sourceIndex + 1] .OR. sourceIndex == preservedSourceIndex
                LOOP
            ENDIF
            IF nullTables == NULL
                nullTables := Dictionary<STRING,LOGIC>{StringComparer.OrdinalIgnoreCase}
            ENDIF
            nullTables[(STRING)source:TableList[sourceIndex]] := FALSE
        NEXT
        runtimeState:NullExtendedTables := nullTables
        RETURN runtimeState
END CLASS

END NAMESPACE
