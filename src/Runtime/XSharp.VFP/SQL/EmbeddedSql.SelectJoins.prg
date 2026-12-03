//
// Copyright (c) XSharp B.V.  All Rights Reserved.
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

BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlEqualityKeyFieldPair
    INTERNAL OuterField AS SqlNameExpressionContext
    INTERNAL InnerField AS SqlNameExpressionContext

    INTERNAL CONSTRUCTOR(outerField AS SqlNameExpressionContext, innerField AS SqlNameExpressionContext)
        SELF:OuterField := outerField
        SELF:InnerField := innerField
        RETURN
END CLASS

INTERNAL CLASS SqlSelectJoinPlan
    INTERNAL OnPredicates AS List<SqlExpressionPlan>
    INTERNAL HashCursor AS SqlHashJoinCursor
    INTERNAL IndexLookup AS SqlJoinIndexLookup

    INTERNAL CONSTRUCTOR(onPredicates AS List<SqlExpressionPlan>, hashCursor AS SqlHashJoinCursor, ;
        indexLookup AS SqlJoinIndexLookup)
        SELF:OnPredicates := onPredicates
        SELF:HashCursor := hashCursor
        SELF:IndexLookup := indexLookup
        RETURN
END CLASS

// Hashes the incoming source once, then probes it for each already-positioned
// left row. Values stored in the buckets are physical record numbers so the
// normal join executor can preserve the RDD's row identity and ordering.
INTERNAL CLASS SqlJoinHashLookup
    PRIVATE STATIC EmptyMatches AS List<LONG>
    PRIVATE _outerKeyCodeBlocks AS IList<CODEBLOCK>
    PRIVATE _buckets AS Dictionary<USUAL[],List<LONG>>
    PRIVATE _probeKey AS USUAL[]

    STATIC CONSTRUCTOR
        EmptyMatches := List<LONG>{}
        RETURN

    INTERNAL CONSTRUCTOR(outerKeyCodeBlocks AS IList<CODEBLOCK>, ;
        buckets AS Dictionary<USUAL[],List<LONG>>)
        SELF:_outerKeyCodeBlocks := outerKeyCodeBlocks
        SELF:_buckets := buckets
        SELF:_probeKey := USUAL[]{outerKeyCodeBlocks:Count}
        RETURN

    INTERNAL METHOD FindMatches() AS List<LONG>
        FOR LOCAL i := 1 AS INT TO SELF:_outerKeyCodeBlocks:Count
            VAR value := (USUAL)SELF:_outerKeyCodeBlocks[i - 1]:Eval()
            SELF:_probeKey[i] := value
            IF value:IsNull
                RETURN EmptyMatches
            ENDIF
        NEXT
        LOCAL matches AS List<LONG>
        IF SELF:_buckets:TryGetValue(SELF:_probeKey, OUT matches)
            RETURN matches
        ENDIF
        RETURN EmptyMatches

    INTERNAL METHOD CreateCursor(outerTable AS STRING) AS SqlHashJoinCursor
        RETURN SqlHashJoinCursor{outerTable, SELF:_outerKeyCodeBlocks, SELF:_buckets}
END CLASS

// Uses the incoming source's active simple-field order to probe one safe
// equality key. The complete ON predicate remains the caller's responsibility.
INTERNAL CLASS SqlJoinIndexLookup
    PRIVATE STATIC EmptyMatches AS List<LONG>
    INTERNAL OuterKeyCodeBlock AS CODEBLOCK
    PRIVATE _innerTable AS STRING
    PRIVATE _innerFieldName AS STRING
    PRIVATE _innerKeyCodeBlock AS CODEBLOCK
    PRIVATE _innerRecordNumbers AS HashSet<LONG>

    STATIC CONSTRUCTOR
        EmptyMatches := List<LONG>{}
        RETURN

    INTERNAL CONSTRUCTOR(innerTable AS STRING, innerFieldName AS STRING, ;
        outerKeyCodeBlock AS CODEBLOCK, innerKeyCodeBlock AS CODEBLOCK, ;
        innerRecordNumbers AS HashSet<LONG>)
        SELF:_innerTable := innerTable
        SELF:_innerFieldName := innerFieldName
        SELF:OuterKeyCodeBlock := outerKeyCodeBlock
        SELF:_innerKeyCodeBlock := innerKeyCodeBlock
        SELF:_innerRecordNumbers := innerRecordNumbers
        RETURN

    INTERNAL PROPERTY HasInnerRecords AS LOGIC GET SELF:_innerRecordNumbers:Count > 0

    INTERNAL METHOD FindMatches() AS List<LONG>
        VAR outerKey := (USUAL)SELF:OuterKeyCodeBlock:Eval()
        IF outerKey:IsNull
            RETURN EmptyMatches
        ENDIF
        VAR areaScope := SqlWorkAreaScope.Capture()
        TRY
            DbSelectArea(SELF:_innerTable)
            VAR indexedMatches := SELF:SeekMatches(outerKey)
            IF indexedMatches != NULL
                RETURN indexedMatches
            ENDIF
            RETURN SELF:ScanMatches(outerKey)
        FINALLY
            areaScope:Restore()
        END TRY

    PRIVATE METHOD SeekMatches(outerKey AS USUAL) AS List<LONG>
        TRY
            VAR matches := List<LONG>{}
            IF SqlIndexHelper.TryCollectEqualitySeekRecNos((OBJECT)outerKey, SELF:_innerRecordNumbers:Count, ;
                { recordNumber => SELF:AddIfInInnerSet(recordNumber, matches) }, SELF:_innerFieldName)
                RETURN IIF(matches:Count == 0, EmptyMatches, matches)
            ENDIF
        CATCH AS Exception
            NOP
        END TRY
        RETURN NULL

    PRIVATE METHOD AddIfInInnerSet(recordNumber AS LONG, matches AS List<LONG>) AS VOID
        IF SELF:_innerRecordNumbers:Contains(recordNumber)
            matches:Add(recordNumber)
        ENDIF
        RETURN

    PRIVATE METHOD ScanMatches(outerKey AS USUAL) AS List<LONG>
        VAR matches := List<LONG>{}
        (SELF:_innerTable)->DbGoTop()
        DO WHILE !(SELF:_innerTable)->Eof()
            VAR recordNumber := (LONG)(SELF:_innerTable)->RecNo()
            IF SELF:_innerRecordNumbers:Contains(recordNumber)
                VAR innerKey := (USUAL)SELF:_innerKeyCodeBlock:Eval()
                IF !innerKey:IsNull .AND. innerKey = outerKey
                    matches:Add(recordNumber)
                ENDIF
            ENDIF
            (SELF:_innerTable)->DbSkip(1)
        ENDDO
        IF matches:Count == 0
            RETURN EmptyMatches
        ENDIF
        RETURN matches
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD TryGetSqlFieldMetadata(tableName AS STRING, fieldName AS STRING, ;
        fieldType OUT STRING, fieldLength OUT INT) AS LOGIC
        fieldType := NULL
        fieldLength := 0
        VAR fieldPosition := (tableName)->FieldPos(fieldName)
        IF fieldPosition <= 0
            RETURN FALSE
        ENDIF
        VAR fieldInfo := (tableName)->DbStruct()[fieldPosition]
        LOCAL descriptor := (STRING)fieldInfo[2] AS STRING
        IF String.IsNullOrEmpty(descriptor)
            RETURN FALSE
        ENDIF
        descriptor := descriptor:ToUpperInvariant()
        IF descriptor:Length == 1
            fieldType := descriptor
        // RddFieldInfo.FieldTypeFlags appends a colon and field flags
        // (e.g. ":0" nullable, ":+" autoincrement, ":B" binary). Accept safe flags
        // so AUTOINC primary keys and nullable/varchar fields can use hash/index joins.
        ELSEIF descriptor:Length >= 3 .AND. descriptor[1] == c':'
            fieldType := descriptor:Substring(0, 1)
        ELSE
            RETURN FALSE
        ENDIF
        fieldLength := (INT)fieldInfo[3]
        RETURN TRUE

    PRIVATE STATIC METHOD HashJoinFieldType(tableName AS STRING, fieldName AS STRING) AS STRING
        LOCAL fieldType AS STRING
        IF TryGetSqlFieldMetadata(tableName, fieldName, OUT fieldType, OUT VAR _)
            RETURN fieldType
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD IsHashJoinFieldType(fieldType AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(fieldType)
            RETURN FALSE
        ENDIF
        RETURN fieldType:Equals("N", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("I", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("B", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("F", StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD IsFloatBackedSqlFieldType(fieldType AS STRING) AS LOGIC
        RETURN String.Equals(fieldType, "N", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(fieldType, "B", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(fieldType, "F", StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD IsSqlEqualityKeyFieldType(fieldType AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(fieldType)
            RETURN FALSE
        ENDIF
        // FLOAT equality can use SET FLOATDELTA, which is approximate and
        // cannot be represented by a stable hash key. Keep those predicates
        // on the baseline path whenever the setting is nonzero.
        IF IsFloatBackedSqlFieldType(fieldType) .AND. RuntimeState.FloatDelta != 0
            RETURN FALSE
        ENDIF
        IF IsHashJoinFieldType(fieldType)
            RETURN TRUE
        ENDIF
        RETURN fieldType:Equals("Y", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("C", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("V", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("D", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("T", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("L", StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD IsNumericSqlFieldType(fieldType AS STRING) AS LOGIC
        RETURN IsSqlEqualityKeyFieldType(fieldType) .AND. ;
               (IsHashJoinFieldType(fieldType) .OR. ;
                String.Equals(fieldType, "Y", StringComparison.OrdinalIgnoreCase))

    PRIVATE STATIC METHOD IsMachineSqlCollation() AS LOGIC
        LOCAL foxCollation := RuntimeState.GetValue<STRING>(Set.CollateFox) AS STRING
        RETURN String.IsNullOrEmpty(foxCollation) .OR. ;
               String.Equals(foxCollation, "MACHINE", StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD SqlEqualityKeyFieldsCompatible(leftTable AS STRING, leftField AS STRING, ;
        rightTable AS STRING, rightField AS STRING) AS LOGIC
        LOCAL leftType AS STRING
        LOCAL leftLength AS INT
        LOCAL rightType AS STRING
        LOCAL rightLength AS INT
        IF !TryGetSqlFieldMetadata(leftTable, leftField, OUT leftType, OUT leftLength) .OR. ;
           !TryGetSqlFieldMetadata(rightTable, rightField, OUT rightType, OUT rightLength)
            RETURN FALSE
        ENDIF
        IF !IsSqlEqualityKeyFieldType(leftType) .OR. !IsSqlEqualityKeyFieldType(rightType)
            RETURN FALSE
        ENDIF
        IF IsNumericSqlFieldType(leftType) .AND. IsNumericSqlFieldType(rightType)
            RETURN TRUE
        ENDIF
        IF !String.Equals(leftType, rightType, StringComparison.OrdinalIgnoreCase)
            RETURN FALSE
        ENDIF
        IF leftType == "C" .OR. leftType == "V"
            IF !IsMachineSqlCollation()
                RETURN FALSE
            ENDIF
            IF leftType == "C"
                RETURN leftLength == rightLength
            ENDIF
            // Under SET ANSI OFF, variable-length VARCHAR values use prefix
            // matching ('AB' = 'ABC'), which cannot be hashed safely.
            RETURN RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD FindHashJoinKeys(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, outerTable AS STRING, innerTable AS STRING, ;
        keys AS IList<SqlEqualityKeyFieldPair>) AS VOID

        IF expression IS SqlParenExpressionContext VAR parenExpr
            FindHashJoinKeys(parenExpr:Expr, tableAliases, outerTable, innerTable, keys)
            RETURN
        ENDIF

        IF expression IS SqlLogicExpressionContext VAR logicExpr
            IF logicExpr:Op:Type == XTokenType.AND
                FindHashJoinKeys(logicExpr:Left, tableAliases, outerTable, innerTable, keys)
                FindHashJoinKeys(logicExpr:Right, tableAliases, outerTable, innerTable, keys)
            ENDIF
            RETURN
        ENDIF

        IF expression IS SqlCompareExpressionContext VAR compareExpr
            IF compareExpr:Op:Type != XTokenType.EQ .OR. ;
               compareExpr:Left IS NOT SqlNameExpressionContext .OR. ;
               compareExpr:Right IS NOT SqlNameExpressionContext
                RETURN
            ENDIF

            VAR leftName := (SqlNameExpressionContext)compareExpr:Left
            VAR rightName := (SqlNameExpressionContext)compareExpr:Right
            IF String.IsNullOrEmpty(leftName:Table) .OR. String.IsNullOrEmpty(rightName:Table)
                RETURN
            ENDIF

            VAR leftDependencies := leftName:GetTableDependencies(tableAliases)
            VAR rightDependencies := rightName:GetTableDependencies(tableAliases)
            IF leftDependencies:Count != 1 .OR. rightDependencies:Count != 1
                RETURN
            ENDIF

            IF leftDependencies[0]:Equals(outerTable, StringComparison.OrdinalIgnoreCase) .AND. ;
               rightDependencies[0]:Equals(innerTable, StringComparison.OrdinalIgnoreCase)
                keys:Add(SqlEqualityKeyFieldPair{leftName, rightName})
            ELSEIF rightDependencies[0]:Equals(outerTable, StringComparison.OrdinalIgnoreCase) .AND. ;
                   leftDependencies[0]:Equals(innerTable, StringComparison.OrdinalIgnoreCase)
                keys:Add(SqlEqualityKeyFieldPair{rightName, leftName})
            ENDIF
        ENDIF
        RETURN

    // Build a lookup for an incoming source against one or more sources on
    // the left side of the current join step. Any failure leaves execution on
    // the ordinary nested-loop path.
    PRIVATE STATIC METHOD TryCreateJoinHashLookup(onClause AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, outerTables AS IList<STRING>, ;
        innerTable AS STRING) AS SqlJoinHashLookup
        RETURN TryCreateJoinHashLookup(onClause, tableAliases, outerTables, innerTable, NULL)

    PRIVATE STATIC METHOD TryCreateJoinHashLookup(onClause AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, outerTables AS IList<STRING>, ;
        innerTable AS STRING, innerRecords AS IList<LONG>) AS SqlJoinHashLookup
        IF !SqlOptimizationsEnabled() .OR. onClause == NULL .OR. ;
           ContainsPotentiallyVolatileExpression(onClause)
            RETURN NULL
        ENDIF

        VAR keyPairs := List<SqlEqualityKeyFieldPair>{}
        FOREACH VAR outerTable IN outerTables
            FindHashJoinKeys(onClause, tableAliases, outerTable, innerTable, keyPairs)
        NEXT
        IF keyPairs:Count == 0
            RETURN NULL
        ENDIF

        VAR outerKeyCodeBlocks := List<CODEBLOCK>{keyPairs:Count}
        VAR innerKeyCodeBlocks := List<CODEBLOCK>{keyPairs:Count}
        FOREACH VAR pair IN keyPairs
            IF !SqlEqualityKeyFieldsCompatible(ResolveOuterTableFor(pair, tableAliases), pair:OuterField:Name, ;
                                               innerTable, pair:InnerField:Name)
                RETURN NULL
            ENDIF
            VAR outerCode := MCompile(pair:OuterField:ToResolvedString(tableAliases))
            VAR innerCode := MCompile(pair:InnerField:ToResolvedString(tableAliases))
            IF outerCode == NULL .OR. innerCode == NULL
                RETURN NULL
            ENDIF
            outerKeyCodeBlocks:Add(outerCode)
            innerKeyCodeBlocks:Add(innerCode)
        NEXT

        VAR buckets := Dictionary<USUAL[],List<LONG>>{SqlEqualityKeyComparer{}}
        TRY
            IF innerRecords != NULL
                FOREACH VAR recordNumber IN innerRecords
                    AddJoinHashRecord(innerTable, recordNumber, innerKeyCodeBlocks, buckets, FALSE)
                NEXT
            ELSE
                (innerTable)->DbGoTop()
                DO WHILE !(innerTable)->Eof()
                    VAR recordNumber := (LONG)(innerTable)->RecNo()
                    AddJoinHashRecord(innerTable, recordNumber, innerKeyCodeBlocks, buckets, TRUE)
                    (innerTable)->DbSkip(1)
                ENDDO
            ENDIF
            RETURN SqlJoinHashLookup{outerKeyCodeBlocks, buckets}
        CATCH AS Exception
            RETURN NULL
        END TRY

    PRIVATE STATIC METHOD AddJoinHashRecord(innerTable AS STRING, recordNumber AS LONG, ;
        innerKeyCodeBlocks AS IList<CODEBLOCK>, buckets AS Dictionary<USUAL[],List<LONG>>, ;
        sourceRecordIsCurrent AS LOGIC) AS VOID
        IF !sourceRecordIsCurrent
            DbGoto(recordNumber, innerTable)
        ENDIF
        VAR key := USUAL[]{innerKeyCodeBlocks:Count}
        FOR LOCAL i := 1 AS INT TO innerKeyCodeBlocks:Count
            key[i] := (USUAL)innerKeyCodeBlocks[i - 1]:Eval()
            IF key[i]:IsNull
                RETURN
            ENDIF
        NEXT
        IF buckets:TryGetValue(key, OUT VAR bucket)
            bucket:Add(recordNumber)
        ELSE
            VAR newBucket := List<LONG>{}
            newBucket:Add(recordNumber)
            buckets[key] := newBucket
        ENDIF
        RETURN

    PRIVATE STATIC METHOD TryCreateJoinIndexLookup(onClause AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, outerTables AS IList<STRING>, ;
        innerTable AS STRING, innerRecords AS IList<LONG>) AS SqlJoinIndexLookup
        IF !SqlOptimizationsEnabled() .OR. onClause == NULL .OR. ;
           ContainsPotentiallyVolatileExpression(onClause)
            RETURN NULL
        ENDIF

        VAR keyPairs := List<SqlEqualityKeyFieldPair>{}
        FOREACH VAR outerTable IN outerTables
            FindHashJoinKeys(onClause, tableAliases, outerTable, innerTable, keyPairs)
        NEXT
        IF keyPairs:Count == 0
            RETURN NULL
        ENDIF

        FOREACH VAR pair IN keyPairs
            VAR resolvedOuterTable := ResolveOuterTableFor(pair, tableAliases)
            VAR outerFieldType := HashJoinFieldType(resolvedOuterTable, pair:OuterField:Name)
            VAR innerFieldType := HashJoinFieldType(innerTable, pair:InnerField:Name)
            VAR compatibleFields := SqlEqualityKeyFieldsCompatible(resolvedOuterTable, pair:OuterField:Name, ;
                innerTable, pair:InnerField:Name)
            VAR activeFieldOrder := IsActiveJoinFieldOrder(innerTable, pair:InnerField:Name)
            // Character/Varchar indexes can use a tag-specific collation or
            // SET ANSI prefix semantics that differ from direct seek equality.
            IF String.Equals(outerFieldType, "C", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(innerFieldType, "C", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(outerFieldType, "V", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(innerFieldType, "V", StringComparison.OrdinalIgnoreCase) .OR. ;
               !compatibleFields .OR. !activeFieldOrder
                LOOP
            ENDIF

            LOCAL outerKeyCodeBlock AS CODEBLOCK
            LOCAL innerKeyCodeBlock AS CODEBLOCK
            TRY
                outerKeyCodeBlock := MCompile(pair:OuterField:ToResolvedString(tableAliases))
                innerKeyCodeBlock := MCompile(pair:InnerField:ToResolvedString(tableAliases))
            CATCH AS Exception
                LOOP
            END TRY
            IF outerKeyCodeBlock == NULL .OR. innerKeyCodeBlock == NULL
                LOOP
            ENDIF

            VAR innerRecordNumbers := HashSet<LONG>{}
            IF innerRecords != NULL
                FOREACH VAR recordNumber IN innerRecords
                    innerRecordNumbers:Add(recordNumber)
                NEXT
            ELSE
                (innerTable)->DbGoTop()
                DO WHILE !(innerTable)->Eof()
                    innerRecordNumbers:Add((LONG)(innerTable)->RecNo())
                    (innerTable)->DbSkip(1)
                ENDDO
            ENDIF
            IF innerRecordNumbers:Count == 0
                RETURN NULL
            ENDIF
            RETURN SqlJoinIndexLookup{innerTable, pair:InnerField:Name, outerKeyCodeBlock, ;
                                      innerKeyCodeBlock, innerRecordNumbers}
        NEXT
        RETURN NULL

    PRIVATE STATIC METHOD IsActiveJoinFieldOrder(tableName AS STRING, fieldName AS STRING) AS LOGIC
        RETURN SqlIndexHelper.IsActiveSimpleFieldOrder(tableName, fieldName, TRUE)

    INTERNAL STATIC METHOD HasPotentialFlatHashJoin(selectCtx AS FoxSelectContext) AS LOGIC
        IF !SqlOptimizationsEnabled() .OR. selectCtx == NULL .OR. ;
           selectCtx:HasNestedJoinGroups .OR. selectCtx:TableList:Count < 3 .OR. ;
           selectCtx:Joins:Count != selectCtx:TableList:Count - 1 .OR. ;
           (selectCtx:DerivedTables != NULL .AND. selectCtx:DerivedTables:Count > 0)
            RETURN FALSE
        ENDIF
        FOR LOCAL joinIndex := 0 AS INT TO selectCtx:Joins:Count - 1
            VAR joinContext := selectCtx:Joins[joinIndex]
            IF joinContext:OnClause == NULL .OR. ;
               joinContext:Kind == FoxSelectJoinKind.Left .OR. ;
               joinContext:Kind == FoxSelectJoinKind.Right .OR. ;
               joinContext:Kind == FoxSelectJoinKind.Full
                LOOP
            ENDIF
            VAR incoming := (STRING)selectCtx:TableList[joinIndex + 1]
            FOR LOCAL outerIndex := 0 AS INT TO joinIndex
                VAR keys := List<SqlEqualityKeyFieldPair>{}
                FindHashJoinKeys(joinContext:OnClause, selectCtx:TableAliases, ;
                    (STRING)selectCtx:TableList[outerIndex], incoming, keys)
                IF keys:Count > 0
                    RETURN TRUE
                ENDIF
            NEXT
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD ResolveOuterTableFor(pair AS SqlEqualityKeyFieldPair, ;
        tableAliases AS IDictionary<STRING,STRING>) AS STRING
        VAR dependencies := pair:OuterField:GetTableDependencies(tableAliases)
        IF dependencies:Count == 1
            RETURN dependencies[0]
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD PrepareSelectJoinPlan(selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
        evaluationContext AS SqlExpressionEvaluationContext) AS SqlSelectJoinPlan
        VAR onPredicates := List<SqlExpressionPlan>{}
        FOREACH VAR joinContext IN selectCtx:Joins
            IF joinContext:Kind == FoxSelectJoinKind.Inner .OR. joinContext:Kind == FoxSelectJoinKind.Left
                PrepareSubqueryExpression(joinContext:OnClause, selectCtx:TableAliases, ;
                    SqlSubqueryPreparationMode.ExecuteImmediately, NULL, evaluationContext:SubqueryResults)
                VAR predicate := SqlExpressionExecutor.CompileValue( ;
                    joinContext:OnClause, evaluationContext)
                onPredicates:Add(predicate)
            ENDIF
        NEXT

        LOCAL hashCursor := NULL AS SqlHashJoinCursor
        LOCAL indexLookup := NULL AS SqlJoinIndexLookup
        // The complete ON predicate remains in OnPredicates and is checked per pair.
        IF SqlOptimizationsEnabled() .AND. tableNames:Count == 2 .AND. selectCtx:Joins:Count == 1 .AND. ;
           selectCtx:Joins[0]:Kind == FoxSelectJoinKind.Inner .AND. ;
           !ContainsPotentiallyVolatileExpression(selectCtx:Joins[0]:OnClause) .AND. ;
           !((STRING)tableNames[1]):Equals((STRING)tableNames[2], StringComparison.OrdinalIgnoreCase)
            VAR outerTable := (STRING)tableNames[1]
            VAR innerTable := (STRING)tableNames[2]
            VAR outerTables := List<STRING>{1}
            outerTables:Add(outerTable)
            indexLookup := TryCreateJoinIndexLookup(selectCtx:Joins[0]:OnClause, ;
                selectCtx:TableAliases, outerTables, innerTable, NULL)
            IF indexLookup != NULL
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoins)
            ELSE
                VAR hashLookup := TryCreateJoinHashLookup(selectCtx:Joins[0]:OnClause, ;
                    selectCtx:TableAliases, outerTables, innerTable)
                IF hashLookup != NULL
                    hashCursor := hashLookup:CreateCursor(outerTable)
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
                ENDIF
            ENDIF
        ENDIF
        RETURN SqlSelectJoinPlan{onPredicates, hashCursor, indexLookup}

END CLASS
END NAMESPACE
