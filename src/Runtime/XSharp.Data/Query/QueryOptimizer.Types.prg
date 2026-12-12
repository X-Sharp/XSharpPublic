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
    INTERNAL HasLower AS LOGIC
    INTERNAL LowerValue AS OBJECT
    INTERNAL LowerInclusive AS LOGIC
    INTERNAL HasUpper AS LOGIC
    INTERNAL UpperValue AS OBJECT
    INTERNAL UpperInclusive AS LOGIC
END CLASS

INTERNAL CLASS SqlOptimizerWorkAreaScope
    INTERNAL TableName AS STRING
    INTERNAL TargetRdd AS IRdd
    INTERNAL SavedScope AS SqlWorkAreaScope
    INTERNAL OpenedByOptimizer AS LOGIC
    INTERNAL SavedFilterActive AS LOGIC
    INTERNAL SavedFilterBlock AS ICodeblock
    INTERNAL SavedFilterText AS STRING
    INTERNAL SavedRecordNumber AS LONG
    INTERNAL SavedOrder AS LONG

    INTERNAL STATIC METHOD TryEnter(tableName AS STRING, scope OUT SqlOptimizerWorkAreaScope) AS LOGIC
        scope := NULL
        LOCAL savedScope := SqlWorkAreaScope.Capture() AS SqlWorkAreaScope
        LOCAL openedByOptimizer := FALSE AS LOGIC
        LOCAL rdd := SqlWorkarea.TryGetRdd(tableName) AS IRdd
        IF rdd != NULL
            SqlWorkarea.SelectAreaFast(rdd:Area)
        ELSE
            IF !DbUseArea(TRUE, "DBFVFP", tableName, tableName, TRUE, FALSE)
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
            IF workarea:FilterInfo != NULL
                captured:SavedFilterActive := workarea:FilterInfo:Active
                captured:SavedFilterBlock := workarea:FilterInfo:FilterBlock
                captured:SavedFilterText := workarea:FilterInfo:FilterText
            ENDIF
        ENDIF
        // Candidate generation evaluates the SQL predicate over the full table,
        // independent of a pre-existing workarea filter. Restore in FINALLY.
        DbSetFilter(NULL)
        scope := captured
        RETURN TRUE

    INTERNAL METHOD Restore() AS VOID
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
            IF SELF:SavedFilterActive
                DbSetFilter(SELF:SavedFilterBlock, SELF:SavedFilterText)
            ELSE
                DbSetFilter(NULL)
            ENDIF
            IF SELF:SavedRecordNumber > 0
                SELF:TargetRdd:GoTo((DWORD)SELF:SavedRecordNumber)
            ENDIF
        ENDIF
        SELF:SavedScope:Restore()
        RETURN
END CLASS

END NAMESPACE
