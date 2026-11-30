//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using XSharp.Data
using XSharp.Data.Query
using XSharp.Parsers
using XSharp.Internal
using XSharp.RDD
using XSharp.RDD.Support
using System.Collections.Generic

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

    STATIC CONSTRUCTOR
        EmptyMatches := List<LONG>{}
        RETURN

    INTERNAL CONSTRUCTOR(outerKeyCodeBlocks AS IList<CODEBLOCK>, ;
        buckets AS Dictionary<USUAL[],List<LONG>>)
        SELF:_outerKeyCodeBlocks := outerKeyCodeBlocks
        SELF:_buckets := buckets
        RETURN

    INTERNAL METHOD FindMatches() AS List<LONG>
        VAR key := USUAL[]{SELF:_outerKeyCodeBlocks:Count}
        FOR LOCAL i := 1 AS INT TO SELF:_outerKeyCodeBlocks:Count
            key[i] := (USUAL)SELF:_outerKeyCodeBlocks[i-1]:Eval()
            IF key[i]:IsNull
                RETURN EmptyMatches
            ENDIF
        NEXT
        LOCAL matches AS List<LONG>
        IF SELF:_buckets:TryGetValue(key, OUT matches)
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
    PRIVATE _innerKeyCodeBlock AS CODEBLOCK
    PRIVATE _innerRecordNumbers AS HashSet<LONG>

    STATIC CONSTRUCTOR
        EmptyMatches := List<LONG>{}
        RETURN

    INTERNAL CONSTRUCTOR(innerTable AS STRING, outerKeyCodeBlock AS CODEBLOCK, ;
        innerKeyCodeBlock AS CODEBLOCK, innerRecordNumbers AS HashSet<LONG>)
        SELF:_innerTable := innerTable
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
        LOCAL previousArea := VoDbGetSelect() AS DWORD
        TRY
            DbSelectArea(SELF:_innerTable)
            VAR indexedMatches := SELF:SeekMatches(outerKey)
            IF indexedMatches != NULL
                RETURN indexedMatches
            ENDIF
            RETURN SELF:ScanMatches(outerKey)
        FINALLY
            IF previousArea > 0
                DbSelectArea(previousArea)
            ENDIF
        END TRY

    PRIVATE METHOD SeekMatches(outerKey AS USUAL) AS List<LONG>
        TRY
            CoreDb.Seek((OBJECT)outerKey, FALSE, FALSE)
            IF !CoreDb.Found()
                RETURN EmptyMatches
            ENDIF
            VAR firstRecord := (LONG)CoreDb.Recno()
            CoreDb.Seek((OBJECT)outerKey, FALSE, TRUE)
            IF !CoreDb.Found()
                RETURN NULL
            ENDIF
            VAR lastRecord := (LONG)CoreDb.Recno()
            CoreDb.Seek((OBJECT)outerKey, FALSE, FALSE)
            IF !CoreDb.Found() .OR. (LONG)CoreDb.Recno() != firstRecord
                RETURN NULL
            ENDIF

            VAR matches := List<LONG>{}
            LOCAL traversed := 0 AS LONG
            DO WHILE traversed <= SELF:_innerRecordNumbers:Count .AND. ;
                     !CoreDb.Eof() .AND. !CoreDb.Bof()
                VAR recordNumber := (LONG)CoreDb.Recno()
                IF SELF:_innerRecordNumbers:Contains(recordNumber)
                    matches:Add(recordNumber)
                ENDIF
                IF recordNumber == lastRecord
                    RETURN matches
                ENDIF
                CoreDb.Skip(1)
                traversed++
            ENDDO
        CATCH AS Exception
            NOP
        END TRY
        RETURN NULL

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

    PRIVATE STATIC METHOD HashJoinFieldType(tableName AS STRING, fieldName AS STRING) AS STRING
        VAR fieldPosition := (tableName)->FieldPos(fieldName)
        IF fieldPosition <= 0
            RETURN NULL
        ENDIF
        VAR structure := (tableName)->DbStruct()
        LOCAL descriptor := (STRING) structure[fieldPosition][2] AS STRING
        IF String.IsNullOrEmpty(descriptor)
            RETURN NULL
        ENDIF
        descriptor := descriptor:ToUpperInvariant()
        IF descriptor:Length == 1
            RETURN descriptor
        ENDIF
        // RddFieldInfo.FieldTypeFlags appends a colon and field flags.
        // Only nullability is needed here; other flags retain the fallback.
        IF descriptor:Length == 3 .AND. descriptor[1] == c':' .AND. descriptor[2] == c'0'
            RETURN descriptor:Substring(0, 1)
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
               fieldType:Equals("D", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("T", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("L", StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD IsNumericSqlFieldType(fieldType AS STRING) AS LOGIC
        RETURN IsSqlEqualityKeyFieldType(fieldType) .AND. ;
               (IsHashJoinFieldType(fieldType) .OR. ;
                String.Equals(fieldType, "Y", StringComparison.OrdinalIgnoreCase))

    PRIVATE STATIC METHOD SqlEqualityKeyFieldsCompatible(leftTable AS STRING, leftField AS STRING, ;
        rightTable AS STRING, rightField AS STRING) AS LOGIC
        VAR leftType := HashJoinFieldType(leftTable, leftField)
        VAR rightType := HashJoinFieldType(rightTable, rightField)
        IF !IsSqlEqualityKeyFieldType(leftType) .OR. !IsSqlEqualityKeyFieldType(rightType)
            RETURN FALSE
        ENDIF
        IF IsNumericSqlFieldType(leftType) .AND. IsNumericSqlFieldType(rightType)
            RETURN TRUE
        ENDIF
        IF !String.Equals(leftType, rightType, StringComparison.OrdinalIgnoreCase)
            RETURN FALSE
        ENDIF
        IF leftType == "C"
            VAR leftPosition := (leftTable)->FieldPos(leftField)
            VAR rightPosition := (rightTable)->FieldPos(rightField)
            VAR leftStructure := (leftTable)->DbStruct()
            VAR rightStructure := (rightTable)->DbStruct()
            RETURN leftStructure[leftPosition][3] == rightStructure[rightPosition][3]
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

            VAR leftName := (SqlNameExpressionContext) compareExpr:Left
            VAR rightName := (SqlNameExpressionContext) compareExpr:Right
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

        VAR outerKeyCodeBlocks := List<CODEBLOCK>{}
        VAR innerKeyCodeBlocks := List<CODEBLOCK>{}
        FOREACH VAR pair IN keyPairs
            IF !SqlEqualityKeyFieldsCompatible(outerTableFor(pair, tableAliases), pair:OuterField:Name, ;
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
        LOCAL hasNull := FALSE AS LOGIC
        FOR LOCAL i := 1 AS INT TO innerKeyCodeBlocks:Count
            key[i] := (USUAL)innerKeyCodeBlocks[i-1]:Eval()
            IF key[i]:IsNull
                hasNull := TRUE
                EXIT
            ENDIF
        NEXT
        IF hasNull
            RETURN
        ENDIF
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
            VAR resolvedOuterTable := outerTableFor(pair, tableAliases)
            VAR outerFieldType := HashJoinFieldType(resolvedOuterTable, pair:OuterField:Name)
            VAR innerFieldType := HashJoinFieldType(innerTable, pair:InnerField:Name)
            VAR compatibleFields := SqlEqualityKeyFieldsCompatible(resolvedOuterTable, pair:OuterField:Name, ;
                innerTable, pair:InnerField:Name)
            VAR activeFieldOrder := IsActiveJoinFieldOrder(innerTable, pair:InnerField:Name)
            // Character indexes can use a tag-specific collation that differs
            // from SQL equality. Keep those joins on the existing safe plans.
            IF String.Equals(outerFieldType, "C", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(innerFieldType, "C", StringComparison.OrdinalIgnoreCase) .OR. ;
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
            RETURN SqlJoinIndexLookup{innerTable, outerKeyCodeBlock, ;
                                      innerKeyCodeBlock, innerRecordNumbers}
        NEXT
        RETURN NULL

    PRIVATE STATIC METHOD IsActiveJoinFieldOrder(tableName AS STRING, fieldName AS STRING) AS LOGIC
        LOCAL previousArea := VoDbGetSelect() AS DWORD
        TRY
            DbSelectArea(tableName)
            VAR orderNumber := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL)
            IF orderNumber <= 0
                RETURN FALSE
            ENDIF
            VAR keyExpression := (USUAL)DbOrderInfo(DBOI_EXPRESSION, "", orderNumber)
            VAR condition := (USUAL)DbOrderInfo(DBOI_CONDITION, "", orderNumber)
            VAR scopeTop := (USUAL)DbOrderInfo(DBOI_SCOPETOP, "", orderNumber, NIL)
            VAR scopeBottom := (USUAL)DbOrderInfo(DBOI_SCOPEBOTTOM, "", orderNumber, NIL)
            IF keyExpression:IsNull .OR. ;
               !String.Equals(keyExpression:ToString():Trim(), fieldName:Trim(), StringComparison.OrdinalIgnoreCase) .OR. ;
               (!condition:IsNull .AND. !String.IsNullOrWhiteSpace(condition:ToString())) .OR. ;
               !IsNull(scopeTop) .OR. !IsNull(scopeBottom)
                RETURN FALSE
            ENDIF
            VAR rddObject := DbInfo(DBI_RDD_OBJECT)
            LOCAL filterActive := FALSE AS LOGIC
            IF rddObject IS Workarea VAR workarea .AND. ;
               workarea:FilterInfo != NULL
                filterActive := workarea:FilterInfo:Active
            ENDIF
            IF filterActive
                RETURN FALSE
            ENDIF
            RETURN TRUE
        CATCH AS Exception
            RETURN FALSE
        FINALLY
            IF previousArea > 0
                DbSelectArea(previousArea)
            ENDIF
        END TRY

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

    PRIVATE STATIC METHOD outerTableFor(pair AS SqlEqualityKeyFieldPair, ;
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
            VAR outerTables := List<STRING>{}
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
