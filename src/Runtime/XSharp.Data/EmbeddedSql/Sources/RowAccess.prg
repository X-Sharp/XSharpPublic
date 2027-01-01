//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.RDD
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

/// A binding borrows the RDD and the live NULL state from its execution scope.
INTERNAL STRUCTURE SqlBoundSource
    INTERNAL Rdd AS IRdd
    INTERNAL Name AS STRING
    INTERNAL Nulls AS Dictionary<STRING,LOGIC>

    INTERNAL PROPERTY IsNullExtended AS LOGIC GET SELF:Nulls != NULL .AND. ;
        SELF:Nulls:TryGetValue(SELF:Name, OUT VAR missing) .AND. missing
END STRUCTURE

INTERNAL STRUCTURE SqlBoundColumn
    INTERNAL Source AS SqlBoundSource
    INTERNAL Position AS DWORD

    INTERNAL PROPERTY Field AS RddFieldInfo GET SELF:Source:Rdd:GetField((INT)SELF:Position)

    INTERNAL METHOD Read() AS USUAL
        IF SELF:Source:IsNullExtended
            RETURN SqlValue.NullValue
        ENDIF
        RETURN SqlValue.FromField(SELF:Source:Rdd:GetValue((INT)SELF:Position))

    INTERNAL METHOD SameField(other AS SqlBoundColumn) AS LOGIC
        RETURN SELF:Position == other:Position .AND. Object.ReferenceEquals(SELF:Source:Rdd, other:Source:Rdd)
END STRUCTURE

/// Tuples have one-based physical record slots. Zero denotes an unmatched source.
/// A candidate offset into a tuple store is never a physical record number.
INTERNAL STATIC CLASS SqlRowPosition
    INTERNAL STATIC METHOD Capture(rdds AS IRdd[], count AS INT, tables := NULL AS IList<STRING>, ;
        state := NULL AS SqlOuterJoinRuntimeState) AS LONG[]
        VAR row := LONG[]{count}
        FOR VAR slot := 1 TO count
            IF state == NULL .OR. !state:IsNullExtended(tables[slot - 1])
                row[slot] := (LONG)rdds[slot]:RecNo
            ENDIF
        NEXT
        RETURN row

    INTERNAL STATIC METHOD Restore(tableNames AS IList<STRING>, tableRdds AS IRdd[], ;
        row AS LONG[], outerJoinState AS SqlOuterJoinRuntimeState, count := -1 AS INT) AS VOID
        LOCAL limit := IIF(count >= 0, count, tableNames:Count) AS INT
        FOR LOCAL sourceIndex := 0 AS INT TO limit - 1
            Position(tableNames[sourceIndex], tableRdds, sourceIndex + 1, row, outerJoinState)
        NEXT
        RETURN

    INTERNAL STATIC METHOD RestoreLeaves(tableNames AS IList<STRING>, tableRdds AS IRdd[], ;
        leafIndices AS IList<INT>, row AS LONG[], outerJoinState AS SqlOuterJoinRuntimeState) AS VOID
        FOR LOCAL i := 0 AS INT TO leafIndices:Count - 1
            VAR leafIndex := leafIndices[i]
            Position(tableNames[leafIndex], tableRdds, leafIndex + 1, row, outerJoinState)
        NEXT
        RETURN

    PRIVATE STATIC METHOD Position(tableName AS STRING, tableRdds AS IRdd[], slot AS INT, ;
        row AS LONG[], outerJoinState AS SqlOuterJoinRuntimeState) AS VOID
        VAR recNo := row[slot]
        outerJoinState?:SetNullExtended(tableName, recNo <= 0)
        IF recNo > 0
            SqlWorkarea.GoToChecked(tableRdds[slot], (DWORD)recNo)
        ENDIF
        RETURN
END CLASS

END NAMESPACE
