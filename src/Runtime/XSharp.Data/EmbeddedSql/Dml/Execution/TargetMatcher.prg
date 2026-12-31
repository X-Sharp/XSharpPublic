//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

/// The current physical record also supplies the final position after a rejected match.
/// Joined matching leaves the first qualifying source positioned for assignments.
INTERNAL STRUCTURE SqlDmlTargetMatcher
    INTERNAL Target AS IRdd
    INTERNAL Count AS LONG
    INTERNAL Record AS LONG
    PRIVATE _sources AS SqlDmlSources
    PRIVATE _where AS SqlExpressionContext
    PRIVATE _plan AS SqlDmlPlan
    PRIVATE _candidates AS RecordBitmap
    PRIVATE _respectDeleted AS LOGIC

    INTERNAL CONSTRUCTOR(target AS IRdd, count AS LONG, sources AS SqlDmlSources, ;
        clause AS SqlExpressionContext, plan AS SqlDmlPlan, candidates AS RecordBitmap, respectDeleted AS LOGIC)
        SELF:Target := target
        SELF:Count := count
        SELF:Record := 0
        SELF:_sources := sources
        SELF:_where := clause
        SELF:_plan := plan
        SELF:_candidates := candidates
        SELF:_respectDeleted := respectDeleted

    INTERNAL METHOD MoveNext() AS LOGIC
        DO WHILE SELF:Record < SELF:Count
            VAR nextRecord := SELF:Record + 1
            IF SELF:_candidates != NULL
                nextRecord := SELF:_candidates:NextMatch(nextRecord)
                // A shared index probe can see a later append beyond the statement's target range.
                IF nextRecord <= 0 .OR. nextRecord > SELF:Count
                    RETURN FALSE
                ENDIF
            ENDIF
            SELF:Record := nextRecord
            IF SqlWorkarea.PositionVisibleRecord(SELF:Target, nextRecord, SELF:_respectDeleted) .AND. ;
               IIF(SELF:_sources == NULL, SqlDmlPredicate.EvaluateDmlWhere(SELF:Target, nextRecord, SELF:_where, SELF:_plan), ;
                   SELF:_sources:Match(SELF:Target, nextRecord, SELF:_where, SELF:_plan))
                RETURN TRUE
            ENDIF
        ENDDO
        RETURN FALSE

    INTERNAL METHOD Finish() AS VOID
        IF SELF:Record > 0
            SqlWriteTarget.Position(SELF:Target, SELF:Record)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD Prepare(clause AS SqlExpressionContext, info AS SqlDmlTargetInfo, ;
        sources AS SqlDmlSources, aliases AS Dictionary<STRING,STRING>, plan AS SqlDmlPlan) AS SqlDmlTargetMatcher
        VAR deleting := !(plan IS SqlUpdatePlan)
        VAR target := SqlWorkarea.GetRddRequired(info:TargetArea, IIF(deleting, "DELETE target", "UPDATE target"))
        SqlWorkarea.SelectAreaFast(target:Area)
        // DELETE observes visibility before reading the count and again after joined preparation.
        VAR respectDeleted := deleting .AND. SetDeleted()
        VAR count := (LONG)target:RecCount
        IF count <= 0
            RETURN SqlDmlTargetMatcher{}
        ENDIF
        IF !deleting
            respectDeleted := SetDeleted()
        ENDIF
        // Buffered joins already have their source rows. Only the target index controls traversal.
        VAR candidates := IIF(sources == NULL .OR. plan:BufferedTarget, SqlDmlCandidates.DmlCandidates(target, clause, count, aliases, plan, NULL, sources), ;
            SqlDmlCandidates.JoinedDmlCandidates(sources, info, clause, aliases, plan, count))
        IF deleting .AND. sources != NULL
            IF sources:Count == 0 .AND. candidates == NULL
                SqlWriteTarget.Position(target, count)
                RETURN SqlDmlTargetMatcher{}
            ENDIF
            respectDeleted := SetDeleted()
        ENDIF
        RETURN SqlDmlTargetMatcher{target, count, sources, clause, plan, candidates, respectDeleted}
END STRUCTURE

END NAMESPACE
