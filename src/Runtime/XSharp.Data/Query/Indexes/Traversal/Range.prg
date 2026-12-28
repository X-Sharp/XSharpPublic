//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

PUBLIC PARTIAL STATIC CLASS SqlIndexHelper
    INTERNAL STATIC METHOD PositionIndex(rdd AS IRdd, fromTop AS LOGIC, descending AS LOGIC, bounds AS SqlRangeBounds) AS VOID
        IF bounds != NULL
            VAR lower := fromTop != descending
            IF IIF(lower, bounds:HasLower, bounds:HasUpper)
                VAR op := IIF(lower, IIF(bounds:LowerInclusive, XTokenType.GTE, XTokenType.GT), ;
                    IIF(bounds:UpperInclusive, XTokenType.LTE, XTokenType.LT))
                VAR key := IIF(lower, bounds:LowerValue, bounds:UpperValue)
                VAR wasFound := rdd:Found
                TRY
                    IF !TryPositionRangeStart(rdd, key, op, descending, OUT VAR _)
                        THROW RddError{"Range seek failed on work area: " + rdd:Alias}
                    ENDIF
                FINALLY
                    rdd:Found := wasFound
                END TRY
                RETURN
            ENDIF
        ENDIF
        IF fromTop
            SqlWorkarea.GoTopChecked(rdd)
        ELSE
            SqlWorkarea.GoBottomChecked(rdd)
        ENDIF
        RETURN

    /// <summary>
    /// Positions the currently selected order at the starting entry of a
    /// range operator (&lt;, &lt;=, &gt;, &gt;=) and returns the skip direction.
    /// </summary>
    PRIVATE STATIC METHOD TryPositionRangeStart(oRdd AS IRdd, boundValue AS OBJECT, op AS XTokenType, ;
        descending AS LOGIC, skipDirection OUT LONG) AS LOGIC
        skipDirection := 0
        IF !descending
            SWITCH op
            CASE XTokenType.GTE
                IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                skipDirection := 1
                RETURN TRUE
            CASE XTokenType.GT
                IF !SqlWorkarea.Seek(oRdd, boundValue, FALSE, TRUE)
                    RETURN FALSE
                ENDIF
                IF oRdd:Found
                    IF !oRdd:Skip(1)
                        RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                    ENDIF
                ELSEIF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                skipDirection := 1
                RETURN TRUE
            CASE XTokenType.LT
                IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                IF oRdd:EoF
                    IF !oRdd:GoBottom()
                        RETURN SqlWorkarea.NavigationFailure(oRdd, "GoBottom")
                    ENDIF
                ELSEIF !oRdd:Skip(-1)
                    RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                ENDIF
                skipDirection := -1
                RETURN TRUE
            CASE XTokenType.LTE
                IF !SqlWorkarea.Seek(oRdd, boundValue, FALSE, TRUE)
                    RETURN FALSE
                ENDIF
                IF !oRdd:Found
                    IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, FALSE)
                        RETURN FALSE
                    ENDIF
                    IF oRdd:EoF
                        IF !oRdd:GoBottom()
                            RETURN SqlWorkarea.NavigationFailure(oRdd, "GoBottom")
                        ENDIF
                    ELSEIF !oRdd:Skip(-1)
                        RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                    ENDIF
                ENDIF
                skipDirection := -1
                RETURN TRUE
            END SWITCH
            RETURN FALSE
        ENDIF

        // Descending index: Top holds largest keys, Bottom holds smallest keys.
        // Seek(val, TRUE, TRUE) maps to internal Last=FALSE in DbfCdx, landing on
        // the smallest key >= val (or EOF if all keys are < val).
        SWITCH op
        CASE XTokenType.GTE
            IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, TRUE)
                RETURN FALSE
            ENDIF
            skipDirection := -1
            RETURN TRUE
        CASE XTokenType.GT
            IF !SqlWorkarea.Seek(oRdd, boundValue, FALSE, FALSE)
                RETURN FALSE
            ENDIF
            IF oRdd:Found
                IF !oRdd:Skip(-1)
                    RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                ENDIF
            ELSEIF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, TRUE)
                RETURN FALSE
            ENDIF
            skipDirection := -1
            RETURN TRUE
        CASE XTokenType.LT
            IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, TRUE)
                RETURN FALSE
            ENDIF
            IF oRdd:EoF
                IF !oRdd:GoTop()
                    RETURN SqlWorkarea.NavigationFailure(oRdd, "GoTop")
                ENDIF
            ELSEIF !oRdd:Skip(1)
                RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
            ENDIF
            skipDirection := 1
            RETURN TRUE
        CASE XTokenType.LTE
            IF !SqlWorkarea.Seek(oRdd, boundValue, FALSE, FALSE)
                RETURN FALSE
            ENDIF
            IF !oRdd:Found
                IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, TRUE)
                    RETURN FALSE
                ENDIF
                IF oRdd:EoF
                    IF !oRdd:GoTop()
                        RETURN SqlWorkarea.NavigationFailure(oRdd, "GoTop")
                    ENDIF
                ELSEIF !oRdd:Skip(1)
                    RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                ENDIF
            ENDIF
            skipDirection := 1
            RETURN TRUE
        END SWITCH
        RETURN FALSE

    /// <summary>
    /// Traverses a one-sided or two-sided bounded range on the currently active
    /// index order, invoking onMatch for each physical RecNo within the range.
    /// For two-sided ranges, always walks forward (Skip(+1)) and terminates
    /// immediately upon crossing the opposite boundary.
    /// </summary>
    PUBLIC STATIC METHOD TryCollectRangeRecNos( ;
        hasLower AS LOGIC, lowerValue AS OBJECT, lowerInclusive AS LOGIC, ;
        hasUpper AS LOGIC, upperValue AS OBJECT, upperInclusive AS LOGIC, ;
        descending AS LOGIC, fieldPos AS INT, maxTraversal AS LONG, ;
        compareToBound AS Func<USUAL, OBJECT, INT>, ;
        onMatch AS Action<LONG>, entriesScanned OUT LONG, ;
        getCurrentKey := NULL AS Func<USUAL>) AS LOGIC
        entriesScanned := 0
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL .OR. (!hasLower .AND. !hasUpper)
            RETURN FALSE
        ENDIF

        LOCAL startOp AS XTokenType
        LOCAL startValue AS OBJECT
        LOCAL stopValue := NULL AS OBJECT
        LOCAL stopOnGreater := FALSE AS LOGIC
        LOCAL stopInclusive := FALSE AS LOGIC

        IF hasLower .AND. hasUpper
            IF compareToBound == NULL .OR. (fieldPos <= 0 .AND. getCurrentKey == NULL)
                RETURN FALSE
            ENDIF
            IF !descending
                startOp := IIF(lowerInclusive, XTokenType.GTE, XTokenType.GT)
                startValue := lowerValue
                stopValue := upperValue
                stopOnGreater := TRUE
                stopInclusive := upperInclusive
            ELSE
                startOp := IIF(upperInclusive, XTokenType.LTE, XTokenType.LT)
                startValue := upperValue
                stopValue := lowerValue
                stopOnGreater := FALSE
                stopInclusive := lowerInclusive
            ENDIF
        ELSEIF hasLower
            startOp := IIF(lowerInclusive, XTokenType.GTE, XTokenType.GT)
            startValue := lowerValue
        ELSE
            startOp := IIF(upperInclusive, XTokenType.LTE, XTokenType.LT)
            startValue := upperValue
        ENDIF

        IF !TryPositionRangeStart(oRdd, startValue, startOp, descending, OUT VAR skipDirection)
            RETURN FALSE
        ENDIF
        RETURN CollectPositionedRange(oRdd, skipDirection, descending, maxTraversal, onMatch, OUT entriesScanned, ;
            fieldPos, getCurrentKey, stopValue, stopOnGreater, stopInclusive, compareToBound)

    INTERNAL STATIC METHOD CollectPositionedRange(oRdd AS IRdd, skipDirection AS LONG, descending AS LOGIC, ;
        maxTraversal AS LONG, onMatch AS Action<LONG>, entriesScanned OUT LONG, fieldPos := 0 AS INT, ;
        getCurrentKey := NULL AS Func<USUAL>, stopValue := NULL AS OBJECT, stopOnGreater := FALSE AS LOGIC, ;
        stopInclusive := FALSE AS LOGIC, compareToBound := NULL AS Func<USUAL, OBJECT, INT>) AS LOGIC
        entriesScanned := 0
        LOCAL movingTowardSmaller := (!descending .AND. skipDirection < 0) .OR. ;
                                     (descending .AND. skipDirection > 0) AS LOGIC

        DO WHILE !oRdd:EoF .AND. !oRdd:BoF
            IF entriesScanned >= maxTraversal
                RETURN FALSE
            ENDIF
            entriesScanned++

            IF getCurrentKey != NULL .OR. fieldPos > 0
                VAR currentVal := IIF(getCurrentKey != NULL, getCurrentKey(), USUAL{oRdd:GetValue(fieldPos)})
                IF IsNil(currentVal) .OR. currentVal:IsNull
                    // NULL keys sort before all non-NULL values in CDX.
                    IF movingTowardSmaller
                        EXIT
                    ENDIF
                    IF !oRdd:Skip(skipDirection)
                        RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                    ENDIF
                    LOOP
                ENDIF
                IF stopValue != NULL
                    LOCAL cmp := compareToBound(currentVal, stopValue) AS INT
                    IF stopOnGreater
                        IF (stopInclusive .AND. cmp > 0) .OR. (!stopInclusive .AND. cmp >= 0)
                            EXIT
                        ENDIF
                    ELSE
                        IF (stopInclusive .AND. cmp < 0) .OR. (!stopInclusive .AND. cmp <= 0)
                            EXIT
                        ENDIF
                    ENDIF
                ENDIF
            ENDIF

            VAR physicalRecNo := (LONG)oRdd:RecNo
            IF physicalRecNo < 1 .OR. physicalRecNo > maxTraversal
                RETURN FALSE
            ENDIF
            onMatch(physicalRecNo)
            IF !oRdd:Skip(skipDirection)
                RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
            ENDIF
        ENDDO
        RETURN TRUE
END CLASS

END NAMESPACE
