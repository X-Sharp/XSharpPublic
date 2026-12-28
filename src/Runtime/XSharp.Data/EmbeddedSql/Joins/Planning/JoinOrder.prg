//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

// Each incoming source contributes one edge to an earlier source. The edge
// keeps its original ON predicate even when traversed in the other direction.
INTERNAL SEALED CLASS SqlJoinLink
    INTERNAL Parent AS INT
    INTERNAL Indexed AS LOGIC
    INTERNAL SingleMatch AS LOGIC
    INTERNAL ReverseOrder AS LONG
    INTERNAL ParentField AS RddFieldInfo
    INTERNAL ChildField AS RddFieldInfo
END CLASS

INTERNAL SEALED CLASS SqlJoinOrder
    INTERNAL Sources AS INT[]
    INTERNAL Links AS INT[]
    INTERNAL Restore AS LOGIC
    INTERNAL Cost AS REAL8
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlJoinPlanner
    INTERNAL STATIC METHOD ChooseJoinOrder(query AS FoxSelectContext, rdds AS IRdd[], ;
        bitmaps AS Dictionary<STRING, RecordBitmap>, scope AS SqlAliasScope) AS SqlJoinOrder
        VAR count := rdds:Length
        IF count < 3 .OR. query:IsDistinct .OR. query:GroupByClause != NULL .OR. query:HavingClause != NULL .OR. ;
           query:SourceAliases == NULL .OR. query:SourceAliases:Count != count
            RETURN NULL
        ENDIF
        VAR sizes := INT[]{count}
        VAR largest := 0
        VAR smallest := Int32.MaxValue
        FOR VAR i := 1 TO count
            sizes[i] := SqlCandidateBitmaps.ForTable(bitmaps, query:TableList[i - 1])?:CountMatches() ?? (INT)rdds[i]:RecCount
            largest := Math.Max(largest, sizes[i])
            smallest := Math.Min(smallest, sizes[i])
        NEXT
        IF smallest == 0 .OR. largest < 1024 .OR. smallest > (largest >> 2)
            RETURN NULL
        ENDIF

        VAR links := SqlJoinLink[]{count}
        FOR VAR i := 2 TO count
            VAR clause := query:Joins[i - 2]
            IF clause:IsCommaSource != query:Joins[0]:IsCommaSource
                RETURN NULL
            ENDIF
            VAR table := query:TableList[i - 1]
            VAR input := SqlJoinLookupInput{clause:OnClause, query:WhereClause, query:TableAliases, ;
                query:TableList:GetRange(0, i - 1), table}
            VAR pairs := SqlJoinLookupPlanner.CollectJoinEquiKeys(input, OUT VAR _)
            IF pairs:Count != 1
                RETURN NULL
            ENDIF
            VAR pair := pairs[0]
            VAR parent := pair:OuterTable
            VAR link := SqlJoinLink{}
            link:Parent := query:TableList:FindIndex({ name => String.Equals(name, parent, StringComparison.OrdinalIgnoreCase) }) + 1
            IF link:Parent <= 0 .OR. link:Parent >= i
                RETURN NULL
            ENDIF
            IF clause:OnClause != NULL
                FOREACH VAR dependency IN clause:OnClause:GetTableDependencies(query:TableAliases)
                    IF !String.Equals(dependency, parent, StringComparison.OrdinalIgnoreCase) .AND. ;
                       !String.Equals(dependency, table, StringComparison.OrdinalIgnoreCase)
                        RETURN NULL
                    ENDIF
                NEXT
            ENDIF
            link:ParentField := SqlFieldBinding.EarlyExitField(pair:OuterField, scope, TRUE)
            link:ChildField := SqlFieldBinding.EarlyExitField(pair:InnerField, scope, TRUE)
            // Ascending exact integer CDX duplicates follow physical record order.
            IF link:ChildField?:FieldType != DbFieldType.Integer .OR. link:ParentField?:FieldType != DbFieldType.Integer
                RETURN NULL
            ENDIF
            VAR tag := SqlJoinIndexEligibility.FindJoinOrder(pair)
            IF tag > 0
                IF !CanReorderIndex(rdds[i], tag, link:ChildField)
                    RETURN NULL
                ENDIF
                link:Indexed := TRUE
                link:SingleMatch := rdds[i]:OrderInfo(DbOrder_Info.DBOI_CANDIDATE, DbOrderInfo{}{Order := tag}) IS LOGIC VAR candidate .AND. candidate
            ENDIF
            IF sizes[i] <= (sizes[link:Parent] >> 2)
                tag := SqlIndexHelper.FindSimpleFieldOrder(parent, link:ParentField:Name, TRUE)
                IF tag > 0 .AND. CanReorderIndex(rdds[link:Parent], tag, link:ParentField)
                    // Same-field hash intersection already restricts both joins without a seek.
                    IF i > 2 .AND. link:Parent == 1 .AND. !link:Indexed .AND. !links[2]:Indexed .AND. ;
                       links[2]:ParentField:Ordinal == link:ParentField:Ordinal .AND. SqlKeyProbe.CanProbe(rdds[1], sizes[1], sizes[i])
                        RETURN NULL
                    ENDIF
                    link:ReverseOrder := tag
                ENDIF
            ENDIF
            links[i] := link
        NEXT

        VAR counts := JoinCountsOnly(query, scope)
        VAR original := EstimateJoinOrder(links, sizes, 1, TRUE, counts, 1)
        VAR best := EstimateJoinOrder(links, sizes, 1, FALSE, counts, 1)
        FOR VAR driver := count DOWNTO 2
            VAR link := links[driver]
            IF link:ReverseOrder == 0
                LOOP
            ENDIF
            VAR trial := EstimateJoinOrder(links, sizes, driver, FALSE, counts, 1)
            IF trial:Cost >= best:Cost .OR. trial:Cost * 2 > original:Cost
                LOOP
            ENDIF
            VAR bitmap := SqlCandidateBitmaps.ForTable(bitmaps, query:TableList[driver - 1])
            VAR fanout := EstimateJoinFanout(rdds[driver], rdds[link:Parent], bitmap, link)
            IF fanout == 0
                LOOP
            ENDIF
            IF fanout > 1
                trial := EstimateJoinOrder(links, sizes, driver, FALSE, counts, fanout)
            ENDIF
            IF trial:Cost < best:Cost
                best := trial
            ENDIF
        NEXT
        RETURN IIF(best:Cost * 2 <= original:Cost, best, NULL)

    PRIVATE STATIC METHOD CanReorderIndex(rdd AS IRdd, order AS LONG, field AS RddFieldInfo) AS LOGIC
        RETURN SqlIndexHelper.SupportsBinaryKeyOptimization(rdd) .AND. !SqlCdxProbe.IsDescendingOrder(rdd, order) .AND. ;
            QueryOptimizer.HasExactFieldKey(rdd, order, field)

    PRIVATE STATIC METHOD JoinCountsOnly(query AS FoxSelectContext, scope AS SqlAliasScope, requireNonNullable := FALSE AS LOGIC) AS LOGIC
        FOREACH VAR expr IN query:SelectList
            IF !(SqlExpressionContext.Unwrap(expr) IS SqlAggregateExpressionContext VAR item) .OR. item:IsDistinct .OR. ;
               !SqlAggregateState.IsCount(item:FunctionToken:Type)
                RETURN FALSE
            ENDIF
            IF !item:IsStar .AND. !(requireNonNullable .AND. SqlAggregateAnalysis.IsLiteralCount(item))
                VAR field := SqlFieldBinding.EarlyExitField(item:Argument, scope, TRUE)
                IF field == NULL .OR. (requireNonNullable .AND. !SqlDirectAggregatePlanner.CanCountField(field))
                    RETURN FALSE
                ENDIF
            ENDIF
        NEXT
        RETURN TRUE

    // Only sample a promising reversed seek. A capped run cannot establish a saving.
    PRIVATE STATIC METHOD EstimateJoinFanout(driver AS IRdd, parent AS IRdd, bitmap AS RecordBitmap, link AS SqlJoinLink) AS INT
        VAR probe := SqlJoinIndexProbe{}{Field := link:ParentField, Order := link:ReverseOrder}
        VAR samples := 0
        SqlWorkarea.RunIndexProbe(driver, { =>
            VAR records := (INT)driver:RecCount
            VAR rec := 0
            FOREACH VAR start IN <INT>{1, 1 + (records >> 1), records}
                IF rec == records
                    EXIT
                ENDIF
                rec := IIF(bitmap == NULL, start, bitmap:NextMatch(Math.Max(start, rec + 1)))
                IF rec <= 0
                    EXIT
                ENDIF
                SqlWorkarea.GoToChecked(driver, (DWORD)rec)
                VAR value := SqlValue.FromField(driver:GetValue(link:ChildField:Ordinal))
                IF SqlKeyProbe.TryNormalize(parent, probe:Field, probe:Order, value, OUT VAR normalized)
                    probe:Keys[++samples] := normalized
                ENDIF
            NEXT
            RETURN TRUE
        })
        IF samples == 0 .OR. !SqlWorkarea.RunIndexProbe(parent, { => probe:Measure(samples, Int32.MaxValue, FALSE) }, probe:Order) .OR. probe:Capped
            RETURN 0
        ENDIF
        RETURN Math.Max(1, (INT)Math.Ceiling((REAL8)probe:Entries / samples))

    PRIVATE STATIC METHOD JoinRestoreLimit(count AS INT) AS INT
        RETURN Math.Min(4096, (INT)(16384 / count))

    // Charge for reading the driver, building hashes or probing indexes, and positioning
    // and testing the resulting pairs. Bound speculative growth on unmeasured hash edges.
    PRIVATE STATIC METHOD EstimateJoinOrder(links AS SqlJoinLink[], sizes AS INT[], driver AS INT, ;
        written AS LOGIC, counts AS LOGIC, fanout AS INT) AS SqlJoinOrder
        VAR count := sizes:Length
        VAR plan := SqlJoinOrder{}{Sources := INT[]{count}, Links := INT[]{count}}
        VAR seen := LOGIC[]{count}
        seen[driver] := TRUE
        plan:Sources[1] := driver
        plan:Restore := !counts .AND. driver != 1
        LOCAL width := (REAL8)sizes[driver] AS REAL8
        plan:Cost := width
        FOR VAR pos := 2 TO count
            VAR best := Double.MaxValue
            LOCAL output := 0.0 AS REAL8
            FOR VAR edge := 2 TO count
                VAR link := links[edge]
                IF seen[edge] == seen[link:Parent] .OR. (written .AND. edge != pos) .OR. ;
                   (pos == 2 .AND. driver != 1 .AND. edge != driver)
                    LOOP
                ENDIF
                VAR incoming := IIF(seen[edge], link:Parent, edge)
                VAR rows := sizes[incoming]
                VAR seek := width <= rows .AND. IIF(seen[edge], link:ReverseOrder > 0, link:Indexed)
                VAR single := rows == 1 .OR. (!seen[edge] .AND. link:SingleMatch)
                VAR matches := IIF(seek, width * IIF(pos == 2, fanout, 1), Math.Min((REAL8)rows, width * IIF(single, 1, 4)))
                VAR cost := IIF(seek, width * 4, width + rows) + matches * 4
                IF cost < best
                    best := cost
                    output := matches
                    plan:Sources[pos] := incoming
                    plan:Links[pos] := edge
                ENDIF
            NEXT
            VAR nextSource := plan:Sources[pos]
            // Moving a single-match lookup across earlier sources preserves their relative order.
            IF !counts .AND. !plan:Restore .AND. sizes[nextSource] > 1 .AND. !links[plan:Links[pos]]:SingleMatch
                FOR VAR j := 1 TO nextSource - 1
                    IF !seen[j]
                        plan:Restore := TRUE
                        EXIT
                    ENDIF
                NEXT
            ENDIF
            seen[nextSource] := TRUE
            plan:Cost += best
            width := output
        NEXT
        IF plan:Restore
            plan:Cost += width * (count + Math.Log(width, 2) / 4)
            IF width > JoinRestoreLimit(count)
                plan:Cost := Double.MaxValue
            ENDIF
        ENDIF
        RETURN plan

    // Only the execution copy follows the physical order. Keep bindings and projections logical.
    INTERNAL STATIC METHOD ApplyJoinOrder(query AS FoxSelectContext, order AS SqlJoinOrder, ;
        bundle AS SqlJoinPredicateBundle) AS FoxSelectContext
        VAR result := SqlSelectBranch.CopySelectBranch(query, query:TargetCursor, TRUE)
        result:FromRoot := NULL
        result:TableList := List<STRING>{order:Sources:Length}
        result:SourceAliases := List<STRING>{order:Sources:Length}
        result:Joins := List<FoxSelectJoinContext>{query:Joins:Count}
        VAR plans := List<SqlJoinPredicate>{bundle:Plans:Count}
        FOR VAR i := 1 TO order:Sources:Length
            VAR source := order:Sources[i] - 1
            VAR table := query:TableList[source]
            result:TableList:Add(table)
            result:SourceAliases:Add(query:SourceAliases[source])
            IF i > 1
                VAR index := order:Links[i] - 2
                VAR join := query:Joins[index]
                result:Joins:Add(FoxSelectJoinContext{}{TableName := table, Alias := query:SourceAliases[source], ;
                    Kind := join:Kind, IsCommaSource := join:IsCommaSource, OnClause := join:OnClause})
                plans:Add(bundle:Plans[index])
            ENDIF
        NEXT
        bundle:Plans := plans
        RETURN result

    INTERNAL STATIC METHOD RestoreJoinOrder(input AS ISqlSelectRowSource, tables AS IList<STRING>, rows AS SqlTupleRows, ;
        driver AS IRdd, records AS List<LONG>) AS LOGIC
        VAR rdds := SqlWorkarea.ResolveRdds(tables)
        VAR limit := JoinRestoreLimit(rdds:Length)
        DO WHILE input:MoveNext()
            IF !rows:CanSortInMemory .OR. rows:Count == limit
                RETURN FALSE
            ENDIF
            // Check the observed fan-out once, before a long run fills the entire buffer.
            IF rows:Count == 128
                VAR completed := records:BinarySearch((LONG)driver:RecNo)
                IF completed >= 2 .AND. (INT64)rows:Count * records:Count > (INT64)limit * completed
                    RETURN FALSE
                ENDIF
            ENDIF
            rows:Add(SqlRowPosition.Capture(rdds, rdds:Length))
        ENDDO
        IF !rows:CanSortInMemory
            RETURN FALSE
        ENDIF
        rows:Sort({ left, right =>
            FOR VAR i := 1 TO left:Length
                IF left[i] != right[i]
                    RETURN left[i]:CompareTo(right[i])
                ENDIF
            NEXT
            RETURN 0
        })
        RETURN TRUE

END CLASS
END NAMESPACE
