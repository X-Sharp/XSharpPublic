//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Parsers
USING XSharp.Data
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL STATIC CLASS QueryOptimizerDiagnostics
    INTERNAL STATIC IndependentCrossTableOrPlans AS INT
    INTERNAL STATIC CrossTableOrCandidatePlans AS INT
    INTERNAL STATIC IndexEqualitySeeks AS INT
    INTERNAL STATIC BoundedRangeScans AS INT
    INTERNAL STATIC InListSeeks AS INT
    INTERNAL STATIC LikePrefixSeeks AS INT
    INTERNAL STATIC IndexRangeEntriesScanned AS INT
    INTERNAL STATIC ExpressionIndexSeeks AS INT
    INTERNAL STATIC CompositePrefixSeeks AS INT
    INTERNAL STATIC NullIndexScans AS INT
END CLASS

INTERNAL CLASS SqlOptimizableTarget
    INTERNAL TableName AS STRING
    INTERNAL CanonicalExpression AS STRING
    INTERNAL IsSimpleField AS LOGIC
    INTERNAL IsDeletedExpression AS LOGIC
    INTERNAL FieldName AS STRING
    INTERNAL BaseFieldName AS STRING
    INTERNAL ExpectedPrefixWidth AS INT
END CLASS

INTERNAL CLASS SimpleComparisonInfo
    INTERNAL TableName AS STRING
    INTERNAL FieldExpression AS SqlExpressionContext
    INTERNAL FieldName AS STRING
    INTERNAL Target AS SqlOptimizableTarget
    INTERNAL InvariantExpression AS SqlExpressionContext
    INTERNAL NormalizedOperator AS XTokenType
    INTERNAL FieldOnRight AS LOGIC
END CLASS

INTERNAL ENUM SqlSeekValueStatus
    MEMBER Unsupported := 0
    MEMBER Valid := 1
    MEMBER Impossible := 2
END ENUM

INTERNAL CLASS SqlIndexFieldMetadata
    INTERNAL FieldName AS STRING
    INTERNAL FieldPosition AS INT
    INTERNAL FieldType AS STRING
    INTERNAL FieldLength AS INT
    INTERNAL Flags AS LONG
    INTERNAL NullableField AS LOGIC
    INTERNAL BinaryField AS LOGIC
END CLASS

INTERNAL CLASS SqlRangeBounds
    INTERNAL TableName AS STRING
    INTERNAL FieldName AS STRING
    INTERNAL Target AS SqlOptimizableTarget
    INTERNAL OrderNumber AS LONG
    INTERNAL RangeField AS RddFieldInfo
    INTERNAL Compare AS Func<USUAL, OBJECT, INT>
    INTERNAL HasLower AS LOGIC
    INTERNAL LowerValue AS OBJECT
    INTERNAL LowerInclusive AS LOGIC
    INTERNAL HasUpper AS LOGIC
    INTERNAL UpperValue AS OBJECT
    INTERNAL UpperInclusive AS LOGIC

    INTERNAL METHOD ContainsKey(key AS USUAL) AS LOGIC
        IF SELF:Compare == NULL
            VAR value := (LONG)key
            RETURN (!SELF:HasLower .OR. IIF(SELF:LowerInclusive, value >= (LONG)SELF:LowerValue, value > (LONG)SELF:LowerValue)) .AND. ;
                (!SELF:HasUpper .OR. IIF(SELF:UpperInclusive, value <= (LONG)SELF:UpperValue, value < (LONG)SELF:UpperValue))
        ENDIF
        RETURN (!SELF:HasLower .OR. SELF:Compare(key, SELF:LowerValue) >= IIF(SELF:LowerInclusive, 0, 1)) .AND. ;
            (!SELF:HasUpper .OR. SELF:Compare(key, SELF:UpperValue) <= IIF(SELF:UpperInclusive, 0, -1))
END CLASS

INTERNAL CLASS SqlOptimizerWorkAreaScope
    INTERNAL TableName AS STRING
    INTERNAL TargetRdd AS IRdd
    INTERNAL SavedScope AS SqlWorkAreaScope
    INTERNAL OpenedByOptimizer AS LOGIC
    INTERNAL SavedFilter AS DbFilterInfo
    INTERNAL SavedRecordNumber AS LONG
    INTERNAL SavedOrder AS LONG

    INTERNAL STATIC METHOD TryEnter(tableName AS STRING, scope OUT SqlOptimizerWorkAreaScope) AS LOGIC
        scope := NULL
        LOCAL savedScope := SqlWorkAreaScope.Capture() AS SqlWorkAreaScope
        LOCAL openedByOptimizer := FALSE AS LOGIC
        LOCAL rdd := SqlWorkarea.TryGetRdd(tableName) AS IRdd
        IF rdd != NULL
            // CDX can treat a filtered BOF + EOF as an empty index. Let the scan restart it.
            IF rdd IS Workarea VAR area .AND. area:HasActiveFilter .AND. area:BoF .AND. area:EoF
                RETURN FALSE
            ENDIF
            SqlWorkarea.SelectAreaFast(rdd:Area)
        ELSE
            IF XSharp.Data.Sql.SqlDatabaseAdapter.OpenSourcesOnly
                RETURN FALSE
            ENDIF
            LOCAL openPath := tableName AS STRING
            VAR activeDbc := DbcManager.ActiveDatabase
            IF activeDbc != NULL_OBJECT
                VAR dbcTable := activeDbc:FindTable(tableName)
                IF dbcTable != NULL_OBJECT
                    openPath := DbcManager.ResolveTablePath(activeDbc, dbcTable, tableName)
                ENDIF
            ENDIF
            IF DbTransactionManager.CurrentLevel > 0 .AND. DbTransactionManager.IsPathTransactable(openPath)
                savedScope:Restore()
                RETURN FALSE
            ENDIF
            IF !DbUseArea(TRUE, "DBFVFP", openPath, tableName, TRUE, TRUE)
                savedScope:Restore()
                RETURN FALSE
            ENDIF
            openedByOptimizer := TRUE
            rdd := RuntimeState.DataSession:CurrentWorkarea
            IF rdd == NULL
                savedScope:Restore()
                RETURN FALSE
            ENDIF
        ENDIF

        VAR captured := SqlOptimizerWorkAreaScope{}
        captured:TableName := tableName
        captured:TargetRdd := rdd
        captured:SavedScope := savedScope
        captured:OpenedByOptimizer := openedByOptimizer
        captured:SavedRecordNumber := (LONG)rdd:RecNo
        captured:SavedOrder := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL)
        IF rdd IS Workarea VAR workarea
            // Candidate generation evaluates the SQL predicate over the full table,
            // independent of a pre-existing workarea filter. Restore in FINALLY.
            workarea:SuspendFilter(OUT VAR savedFilter)
            captured:SavedFilter := savedFilter
        ELSE
            DbSetFilter(NULL)
        ENDIF
        scope := captured
        RETURN TRUE

    INTERNAL METHOD Restore() AS VOID
        TRY
            IF SELF:OpenedByOptimizer
                IF SELF:TargetRdd != NULL
                    SqlWorkarea.SelectAreaFast(SELF:TargetRdd:Area)
                    DbCloseArea()
                ENDIF
            ELSEIF SELF:TargetRdd != NULL
                SqlWorkarea.SelectAreaFast(SELF:TargetRdd:Area)
                IF (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != SELF:SavedOrder
                    DbSetOrder(SELF:SavedOrder)
                ENDIF
                IF SELF:SavedFilter != NULL .AND. SELF:TargetRdd IS Workarea VAR workarea
                    workarea:RestoreFilter(SELF:SavedFilter)
                ELSE
                    DbSetFilter(NULL)
                ENDIF
                IF SELF:SavedRecordNumber > 0
                    SqlWorkarea.GoToChecked(SELF:TargetRdd, (DWORD)SELF:SavedRecordNumber)
                ENDIF
            ENDIF
        FINALLY
            SELF:SavedScope:Restore()
        END TRY
        RETURN
END CLASS

END NAMESPACE
