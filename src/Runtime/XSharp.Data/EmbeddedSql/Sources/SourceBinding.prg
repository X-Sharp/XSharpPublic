//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL SEALED CLASS SqlBoundReader
    INTERNAL Binding AS SqlSourceBinding
    INTERNAL Cursor AS SqlOwnedCursor

    INTERNAL STATIC METHOD Release(owner AS FoxSelectContext, entries AS List<SqlBoundReader>, failures REF List<Exception>) AS VOID
        FOR VAR index := entries:Count - 1 DOWNTO 0
            VAR entry := entries[index]
            entry:Binding:Restore(owner)
            entry:Cursor:TryClose(REF failures)
        NEXT
        entries:Clear()
        RETURN
END CLASS

// Source names are temporarily redirected during execution. Grouped joins
// use their leaf indices and have no corresponding flat join to rewrite.
INTERNAL STRUCTURE SqlSourceBinding
    PRIVATE _index AS INT
    PRIVATE _alias AS STRING
    PRIVATE _table AS STRING
    PRIVATE _target AS STRING
    PRIVATE _join AS FoxSelectJoinContext
    PRIVATE _joinTable AS STRING

    INTERNAL CONSTRUCTOR(owner AS FoxSelectContext, index AS INT, sourceAlias AS STRING, target AS STRING)
        SELF:_index := index
        SELF:_alias := sourceAlias
        SELF:_table := owner:TableList[index]
        SELF:_target := target
        IF index > 0 .AND. !owner:HasNestedJoinGroups .AND. index <= owner:Joins:Count
            SELF:_join := owner:Joins[index - 1]
            SELF:_joinTable := SELF:_join:TableName
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ContainsName(tableNames AS IList<STRING>, candidate AS STRING) AS LOGIC
        FOR VAR i := 0 TO tableNames:Count - 1
            IF String.Equals(tableNames[i], candidate, StringComparison.OrdinalIgnoreCase)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    INTERNAL STATIC METHOD SourceAlias(sourceContext AS FoxSelectContext, sourceIndex AS INT) AS STRING
        IF sourceContext:SourceAliases != NULL .AND. sourceIndex < sourceContext:SourceAliases:Count .AND. ;
           !String.IsNullOrEmpty(sourceContext:SourceAliases[sourceIndex])
            RETURN sourceContext:SourceAliases[sourceIndex]
        ENDIF
        RETURN (STRING)sourceContext:TableList[sourceIndex]

    INTERNAL METHOD Apply(owner AS FoxSelectContext, name AS STRING) AS VOID
        owner:TableList[SELF:_index] := name
        owner:TableAliases[SELF:_alias] := name
        IF SELF:_join != NULL
            SELF:_join:TableName := name
        ENDIF
        RETURN

    INTERNAL METHOD Restore(owner AS FoxSelectContext) AS VOID
        owner:TableList[SELF:_index] := SELF:_table
        owner:TableAliases[SELF:_alias] := SELF:_target
        IF SELF:_join != NULL
            SELF:_join:TableName := SELF:_joinTable
        ENDIF
        RETURN
END STRUCTURE

END NAMESPACE
