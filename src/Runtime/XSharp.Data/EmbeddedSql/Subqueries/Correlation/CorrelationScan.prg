//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlCorrelationScan
    INTERNAL STATIC METHOD Run(scan AS SqlCorrelationPlan, onRow AS Action<USUAL[]>) AS VOID
        VAR query := scan:Query
        VAR innerTable := (STRING)query:TableList[0]
        VAR innerAliases := query:TableAliases
        VAR remainder := scan:Remainder
        IF !SqlSubqueryPosition.TryEnter(innerTable, OUT VAR position, OUT VAR innerRdd)
            RETURN
        ENDIF
        TRY
            LOCAL recordCount := (LONG)innerRdd:RecCount AS LONG
            IF recordCount <= 0
                RETURN
            ENDIF

            LOCAL predicate := NULL AS SqlExpressionPlan
            LOCAL bitmap := NULL AS RecordBitmap
            LOCAL useDirectBitmap := FALSE AS LOGIC
            LOCAL respectDeleted := SetDeleted() AS LOGIC
            IF remainder != NULL
                predicate := SqlExpressionExecutor.CompilePredicate(remainder, ;
                    SqlExpressionEvaluationContext{innerAliases}{DirectFieldScope := scan:DirectScope})
                VAR candidate := SqlExpressionSafety.CandidatePredicate(remainder, scan:DirectScope ?? SqlAliasScope{innerAliases}, NULL, TRUE)
                VAR candidateBitmap := SqlBitmapAccess.SingleTableCandidates(candidate, SqlIndexBinding{IIF(candidate == remainder, predicate, NULL)}, ;
                    innerAliases, innerRdd, recordCount, innerTable)
                IF candidateBitmap != NULL .AND. !candidateBitmap:IsAllMatch()
                    bitmap := candidateBitmap
                    IF bitmap:NextMatch(1) == 0
                        RETURN
                    ENDIF
                    useDirectBitmap := SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd)
                ENDIF
            ENDIF

            LOCAL rows := NULL AS List<LONG>
            IF (bitmap == NULL .OR. useDirectBitmap) .AND. !respectDeleted .AND. scan:OuterField != NULL
                rows := SqlCorrelationProbes.CorrelationRecords(scan, innerRdd, recordCount, bitmap)
                IF rows != NULL .AND. bitmap != NULL
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelationBitmapProbes)
                ENDIF
                IF scan:Counts != NULL .AND. scan:Counts:Count > 0
                    RETURN
                ENDIF
            ENDIF
            VAR positions := scan:Keys:Positions
            VAR values := USUAL[]{positions:Length}
            VAR firstKey := positions:Length - scan:Keys:KeyPlans:Count + 1
            VAR walk := SqlCandidateWalk{innerRdd, rows, bitmap, useDirectBitmap, respectDeleted}
            DO WHILE walk:MoveNext()
                IF predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True
                    VAR valid := TRUE
                    FOR VAR i := 1 TO positions:Length
                        VAR value := SqlValue.FromField(innerRdd:GetValue(positions[i]))
                        values[i] := value
                        IF i >= firstKey .AND. value:IsNull
                            valid := FALSE
                        ENDIF
                    NEXT
                    IF valid
                        onRow(values)
                    ENDIF
                ENDIF
            ENDDO
        FINALLY
            position:Restore()
        END TRY
        RETURN
END CLASS

END NAMESPACE
