//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Text
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlSelectResultRow
    PUBLIC PROPERTY Values AS USUAL[] AUTO
    PUBLIC PROPERTY SortValues AS USUAL[] AUTO
    PUBLIC PROPERTY Sequence AS LONG AUTO

    INTERNAL CONSTRUCTOR(values AS USUAL[], sortValues AS USUAL[], sequence AS LONG)
        SELF:Values := values
        SELF:SortValues := sortValues
        SELF:Sequence := sequence
        RETURN
END CLASS

// Retained projections, sort expressions and sequence must survive together.
// Standalone ordering and reusable indexed tie buffers stay in memory.
INTERNAL SEALED CLASS SqlResultRows INHERIT SqlStoredRows<SqlSelectResultRow>
    INTERNAL CONSTRUCTOR(spill AS LOGIC, capacity := 0 AS INT)
        IF !spill
            SELF:_storage := NULL
        ENDIF
        SELF:Capacity := capacity
        RETURN

    INTERNAL PROPERTY Capacity AS INT
        SET
            IF SELF:_storage == NULL
                SELF:_rows:Capacity := value
            ENDIF
        END SET
    END PROPERTY

    PROTECTED OVERRIDE METHOD Encode(item AS SqlSelectResultRow) AS USUAL[]
        VAR count := item:Values:Length
        VAR extra := item:SortValues?:Length ?? 0
        VAR values := USUAL[]{2 + count + extra}
        values[1] := item:Sequence
        values[2] := count
        System.Array.Copy(item:Values, 0, values, 2, count)
        IF extra > 0
            System.Array.Copy(item:SortValues, 0, values, 2 + count, extra)
        ENDIF
        RETURN values

    PROTECTED OVERRIDE METHOD Decode(values AS USUAL[]) AS SqlSelectResultRow
        VAR count := (INT)values[2]
        VAR row := USUAL[]{count}
        System.Array.Copy(values, 2, row, 0, count)
        VAR extra := values:Length - 2 - count
        LOCAL keys := NULL AS USUAL[]
        IF extra > 0
            keys := USUAL[]{extra}
            System.Array.Copy(values, 2 + count, keys, 0, extra)
        ENDIF
        RETURN SqlSelectResultRow{row, keys, (LONG)values[1]}

    INTERNAL METHOD Order(comparer AS SqlSelectResultRowComparer, count := -1 AS INT) AS VOID
        IF SELF:Spilled
            SELF:Sort({ a, b => comparer:Compare(a, b) })
        ELSE
            SELF:_rows:Sort(0, IIF(count < 0, SELF:Count, count), comparer)
        ENDIF
        RETURN
END CLASS

INTERNAL CLASS SqlSelectResultRowComparer IMPLEMENTS IComparer<SqlSelectResultRow>
    PRIVATE _orderBy AS IList<FoxOrderByItem>

    INTERNAL CONSTRUCTOR(orderBy AS IList<FoxOrderByItem>)
        SELF:_orderBy := orderBy
        RETURN

    INTERNAL STATIC METHOD CompareKeyValues(leftVal AS USUAL, rightVal AS USUAL) AS INT
        LOCAL leftNull := IsNil(leftVal) .OR. leftVal:IsNull AS LOGIC
        LOCAL rightNull := IsNil(rightVal) .OR. rightVal:IsNull AS LOGIC
        IF leftNull .OR. rightNull
            IF leftNull == rightNull
                RETURN 0
            ENDIF
            RETURN IIF(leftNull, -1, 1)
        ENDIF
        IF leftVal:IsString .AND. rightVal:IsString
            IF SqlEqualityValueComparer.General
                RETURN StringComparer.InvariantCultureIgnoreCase:Compare((STRING)leftVal, (STRING)rightVal)
            ELSEIF SqlKeySemantics.IsMachineCollation()
                RETURN String.CompareOrdinal((STRING)leftVal, (STRING)rightVal)
            ENDIF
        ENDIF
        RETURN leftVal:CompareTo(rightVal)

    INTERNAL STATIC METHOD AreSortKeysEqual(left AS SqlSelectResultRow, right AS SqlSelectResultRow) AS LOGIC
        IF left:SortValues == NULL .OR. right:SortValues == NULL .OR. ;
           left:SortValues:Length != right:SortValues:Length
            RETURN FALSE
        ENDIF
        FOR LOCAL i := 1 AS INT TO left:SortValues:Length
            IF CompareKeyValues(left:SortValues[i], right:SortValues[i]) != 0
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PUBLIC METHOD Compare(left AS SqlSelectResultRow, right AS SqlSelectResultRow) AS INT
        FOR LOCAL i := 0 AS INT UPTO left:SortValues:Length - 1
            VAR difference := CompareKeyValues(left:SortValues[i + 1], right:SortValues[i + 1])
            IF difference != 0
                RETURN IIF(_orderBy != NULL .AND. _orderBy[i]:Descending, -difference, difference)
            ENDIF
        NEXT
        RETURN left:Sequence:CompareTo(right:Sequence)
END CLASS

// The root is the worst retained row. Keep ties outside the heap because
// sequence stabilizes the ordering but must not break a VFP cutoff tie.
INTERNAL SEALED CLASS SqlTopRows
    PRIVATE INITONLY _rows AS SqlResultRows
    PRIVATE INITONLY _ties AS SqlResultRows
    PRIVATE INITONLY _limit AS INT
    PRIVATE INITONLY _order AS SqlSelectResultRowComparer
    PRIVATE _seen AS INT
    PRIVATE _peak AS INT
    [ThreadStatic];
    INTERNAL STATIC LastPeak AS INT
    [ThreadStatic];
    INTERNAL STATIC LastDiscarded AS INT
    [ThreadStatic];
    INTERNAL STATIC LastCandidates AS INT

    INTERNAL CONSTRUCTOR(plan AS SqlSelectOutputPlan, orderBy AS IList<FoxOrderByItem>)
        SELF:_rows := plan:OrderedRows
        SELF:_ties := SqlResultRows{plan:IsDistinct}
        SELF:_limit := plan:MaxRecords
        SELF:_order := SqlSelectResultRowComparer{orderBy}
        RETURN

    // Return only a row that is no longer retained by the heap or its cutoff ties.
    INTERNAL METHOD Add(row AS SqlSelectResultRow) AS SqlSelectResultRow
        SELF:_seen++
        VAR rows := SELF:_rows
        IF rows:Count < SELF:_limit
            VAR pos := rows:Count
            rows:Add(row)
            DO WHILE pos > 0
                VAR parent := (pos - 1) >> 1
                IF SELF:_order:Compare(row, rows[parent]) <= 0
                    EXIT
                ENDIF
                rows[pos] := rows[parent]
                pos := parent
            ENDDO
            rows[pos] := row
        ELSEIF SELF:_order:Compare(row, rows[0]) < 0
            VAR old := rows[0]
            LOCAL pos := 0 AS INT
            DO WHILE pos < (rows:Count >> 1)
                VAR child := pos * 2 + 1
                IF child + 1 < rows:Count .AND. SELF:_order:Compare(rows[child + 1], rows[child]) > 0
                    child++
                ENDIF
                IF SELF:_order:Compare(row, rows[child]) >= 0
                    EXIT
                ENDIF
                rows[pos] := rows[child]
                pos := child
            ENDDO
            rows[pos] := row
            IF SqlSelectResultRowComparer.AreSortKeysEqual(old, rows[0])
                SELF:_ties:Add(old)
            ELSE
                SELF:_ties:Clear()
                RETURN old
            ENDIF
        ELSEIF SqlSelectResultRowComparer.AreSortKeysEqual(row, rows[0])
            SELF:_ties:Add(row)
        ELSE
            RETURN row
        ENDIF
        SELF:_peak := Math.Max(SELF:_peak, rows:Count + SELF:_ties:Count)
        RETURN NULL

    INTERNAL METHOD Finish() AS VOID
        FOREACH VAR row IN SELF:_ties
            SELF:_rows:Add(row)
        NEXT
        LastCandidates := SELF:_seen
        LastPeak := SELF:_peak
        LastDiscarded := SELF:_seen - SELF:_rows:Count
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    // The sort comparer reads every slot, including when testing the TOP cutoff.
    PRIVATE STATIC METHOD CanShareSortValues(ordinals AS INT[], columnCount AS INT) AS LOGIC
        IF ordinals:Length != columnCount
            RETURN FALSE
        ENDIF
        FOR VAR i := 1 TO columnCount
            IF ordinals[i] != i
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD ResolveOrderByProjectionIndex(orderExpression AS SqlExpressionContext, ;
        projections AS IList<SqlSelectProjection>, aliases AS IDictionary<STRING,STRING>, validate := TRUE AS LOGIC) AS INT
        IF orderExpression == NULL .OR. projections == NULL .OR. projections:Count == 0
            RETURN 0
        ENDIF
        IF SqlExpressionAnalysis.TryOrdinal(orderExpression, OUT VAR ordinal)
            IF ordinal >= 1 .AND. ordinal <= projections:Count
                RETURN ordinal
            ENDIF
            IF validate
                THROW SqlErrors.Create(SqlErrorCode.InvalidOrderByClause, "ORDER BY ordinal is outside the SELECT list")
            ENDIF
            RETURN 0
        ENDIF
        IF SqlExpressionContext.Unwrap(orderExpression) IS SqlNameExpressionContext VAR nameExpression .AND. ;
           String.IsNullOrEmpty(nameExpression:Table)
            IF SqlAliasScope.HasField(aliases, nameExpression:Name)
                // Reuse a projected source field even if another column has taken its name.
                FOR VAR index := 0 TO projections:Count - 1
                    IF SqlGroupExpression.Matches(nameExpression, projections[index]:Expression, aliases)
                        RETURN index + 1
                    ENDIF
                NEXT
                RETURN 0
            ENDIF
            FOR LOCAL i := 0 AS INT TO projections:Count - 1
                IF !String.IsNullOrEmpty(projections[i]:Alias) .AND. ;
                   nameExpression:Name:Equals(projections[i]:Alias, StringComparison.OrdinalIgnoreCase)
                    RETURN i + 1
                ENDIF
            NEXT
            FOR LOCAL i := 0 AS INT TO projections:Count - 1
                IF !String.IsNullOrEmpty(projections[i]:LongOutputName) .AND. ;
                   nameExpression:Name:Equals(projections[i]:LongOutputName, StringComparison.OrdinalIgnoreCase)
                    RETURN i + 1
                ENDIF
            NEXT
        ENDIF
        RETURN 0

    PRIVATE STATIC METHOD EvaluateTopSpecification(selectCtx AS FoxSelectContext, ;
        expressionContext AS SqlExpressionEvaluationContext, ;
        maxRecords OUT LONG, topPercent OUT LOGIC, topPercentValue OUT REAL8) AS VOID
        maxRecords := -1
        topPercent := selectCtx:TopPercent
        topPercentValue := 0.0

        IF selectCtx:TopExpression == NULL .AND. String.IsNullOrEmpty(selectCtx:TopCount)
            RETURN
        ENDIF

        LOCAL rawValue AS USUAL
        IF selectCtx:TopExpression != NULL
            VAR topPlan := SqlExpressionExecutor.CompileValue(selectCtx:TopExpression, expressionContext)
            rawValue := topPlan:Value()
        ELSE
            IF !Double.TryParse(selectCtx:TopCount:Trim(), System.Globalization.NumberStyles.Float, ;
                System.Globalization.CultureInfo.InvariantCulture, OUT VAR parsedInt)
                THROW Error{"Invalid TOP expression: " + selectCtx:TopCount}
            ENDIF
            rawValue := parsedInt
        ENDIF

        IF IsNil(rawValue) .OR. rawValue:IsNull .OR. !rawValue:IsNumeric
            THROW Error{"TOP requires a numeric expression"}
        ENDIF

        LOCAL numericValue := Convert.ToDouble(rawValue:Value) AS REAL8
        IF topPercent
            IF numericValue <= 0.0 .OR. numericValue > 100.0
                THROW Error{"TOP PERCENT value must be between 0.01 and 100"}
            ENDIF
            topPercentValue := numericValue
        ELSE
            LOCAL count := (LONG)Math.Truncate(numericValue) AS LONG
            IF count <= 0
                THROW Error{"TOP value must be greater than zero"}
            ENDIF
            maxRecords := count
        ENDIF
        RETURN
END CLASS

END NAMESPACE
