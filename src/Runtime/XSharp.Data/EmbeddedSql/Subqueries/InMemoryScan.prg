//
// Copyright (c) XSharp B.V.  All Rights Reserved.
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

INTERNAL STATIC CLASS SqlInMemoryScan
    INTERNAL STATIC METHOD Run(plan AS SqlInMemorySubqueryPlan, innerRdd AS IRdd, ;
        kind AS SqlInMemorySubqueryKind, result AS SqlSubqueryResult) AS LOGIC
        LOCAL recordCount := (LONG)innerRdd:RecCount AS LONG

        VAR output := SqlInMemoryAccumulator{plan, kind}
        TRY
            VAR direct := output:AggGroup != NULL .AND. plan:TryReadAggregate(innerRdd, output:AggGroup)
            VAR bitmap := plan:InnerBitmap
            VAR firstMatch := IIF(bitmap != NULL, bitmap:NextMatch(1), 0)
            IF !direct .AND. recordCount > 0 .AND. (bitmap == NULL .OR. firstMatch > 0)
                LOCAL respectDeleted := SetDeleted() AS LOGIC
                LOCAL useDirectBitmap := bitmap != NULL .AND. SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd) AS LOGIC
                VAR predicate := plan:WherePlan

                VAR candidates := SqlCandidates.Probe(plan:Lookup)
                IF useDirectBitmap .OR. candidates != NULL
                    VAR pos := 0
                    VAR nextRec := IIF(candidates == NULL, firstMatch, IIF(candidates:Count > 0, candidates[0], 0))
                    DO WHILE nextRec > 0
                        IF SqlWorkarea.PositionVisibleRecord(innerRdd, nextRec, respectDeleted) .AND. ;
                           (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                            IF output:Add(plan)
                                EXIT
                            ENDIF
                        ENDIF
                        IF candidates != NULL
                            pos++
                            nextRec := IIF(pos < candidates:Count, candidates[pos], 0)
                        ELSE
                            nextRec := bitmap:NextMatch(nextRec + 1)
                        ENDIF
                    ENDDO
                ELSE
                    SqlWorkarea.GoTopChecked(innerRdd)
                    DO WHILE !innerRdd:EoF
                        LOCAL currentRec := (LONG)innerRdd:RecNo AS LONG
                        IF (bitmap == NULL .OR. bitmap:GetMatchState(currentRec) == RecordBitmap.RecordMatchState.Match) .AND. ;
                           (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                            IF output:Add(plan)
                                EXIT
                            ENDIF
                        ENDIF
                        SqlWorkarea.SkipChecked(innerRdd, 1)
                    ENDDO
                ENDIF
            ENDIF
            output:Complete(plan, result)
            RETURN TRUE
        FINALLY
            output:Dispose()
        END TRY
END CLASS

END NAMESPACE
