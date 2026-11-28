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
using XSharp.RDD.Enums
using System.Collections.Generic
using System.IO
using System.Linq
using System.Text
using System.Text.RegularExpressions

BEGIN NAMESPACE XSharp.VFP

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

INTERNAL CLASS SqlSelectResultRowComparer IMPLEMENTS IComparer<SqlSelectResultRow>
    PRIVATE _orderBy AS IList<FoxOrderByItem>

    INTERNAL CONSTRUCTOR(orderBy AS IList<FoxOrderByItem>)
        SELF:_orderBy := orderBy
        RETURN

    PUBLIC METHOD Compare(left AS SqlSelectResultRow, right AS SqlSelectResultRow) AS INT
        FOR LOCAL i := 0 AS INT UPTO _orderBy:Count - 1
            VAR difference := left:SortValues[i+1]:CompareTo(right:SortValues[i+1])
            IF difference != 0
                RETURN IIF(_orderBy[i]:Descending, -difference, difference)
            ENDIF
        NEXT
        RETURN left:Sequence:CompareTo(right:Sequence)
END CLASS

INTERNAL CLASS SqlAggregateState
    PUBLIC PROPERTY FunctionType AS XTokenType AUTO
    PUBLIC PROPERTY Count AS LONG AUTO
    PUBLIC PROPERTY NumericTotal AS FLOAT AUTO
    PUBLIC PROPERTY Value AS USUAL AUTO
    PUBLIC PROPERTY HasValue AS LOGIC AUTO
    INTERNAL CONSTRUCTOR(functionType AS XTokenType)
        SELF:FunctionType := functionType
        SELF:Count := 0
        SELF:NumericTotal := 0
        SELF:HasValue := FALSE
        RETURN
END CLASS

INTERNAL CLASS SqlAggregateGroup
    PUBLIC PROPERTY KeyValues AS USUAL[] AUTO
    PUBLIC PROPERTY States AS Dictionary<SqlAggregateExpressionContext,SqlAggregateState> AUTO
    PUBLIC PROPERTY Sequence AS LONG AUTO
    PUBLIC PROPERTY InputCount AS LONG AUTO
    PUBLIC PROPERTY SourceRecordNumbers AS LONG[] AUTO
    INTERNAL CONSTRUCTOR(keyValues AS USUAL[], aggregates AS IList<SqlAggregateExpressionContext>, sequence AS LONG)
        SELF:KeyValues := keyValues
        SELF:Sequence := sequence
        SELF:InputCount := 0
        SELF:States := Dictionary<SqlAggregateExpressionContext,SqlAggregateState>{}
        FOREACH VAR aggregate IN aggregates
            SELF:States[aggregate] := SqlAggregateState{aggregate:FunctionToken:Type}
        NEXT
        RETURN
END CLASS

INTERNAL STATIC CLASS SqlOptimizationDiagnostics
    INTERNAL STATIC CorrelatedInPlans AS INT
    INTERNAL STATIC HashJoins AS INT
    INTERNAL STATIC ExistsExecutions AS INT
    INTERNAL STATIC ScalarExecutions AS INT
    INTERNAL STATIC CorrelatedScalarCachePlans AS INT
    INTERNAL STATIC CorrelatedScalarCacheHits AS INT
    INTERNAL STATIC CorrelatedScalarNullKeys AS INT
    INTERNAL STATIC MembershipBitmaps AS INT
    INTERNAL STATIC MembershipCandidates AS INT
    INTERNAL STATIC MembershipScanned AS INT
    INTERNAL STATIC DerivedTableExecutions AS INT
END CLASS

INTERNAL CLASS SqlCorrelatedScalarMemo
    INTERNAL OuterValueCodeBlocks AS IList<CODEBLOCK>
    INTERNAL Values AS Dictionary<USUAL[],USUAL>

    INTERNAL CONSTRUCTOR(outerValueCodeBlocks AS IList<CODEBLOCK>)
        SELF:OuterValueCodeBlocks := outerValueCodeBlocks
        SELF:Values := Dictionary<USUAL[],USUAL>{SqlEqualityKeyComparer{}}
        RETURN
END CLASS

INTERNAL CLASS SqlEqualityKeyComparer IMPLEMENTS IEqualityComparer<USUAL[]>
    PUBLIC METHOD Equals(left AS USUAL[], right AS USUAL[]) AS LOGIC
        IF left == right
            RETURN TRUE
        ENDIF
        IF left == NULL .OR. right == NULL .OR. left:Length != right:Length
            RETURN FALSE
        ENDIF
        FOR LOCAL i := 1 AS INT TO left:Length
            IF UsualType(left[i]) == __UsualType.String .AND. UsualType(right[i]) == __UsualType.String
                IF !String.Equals(left[i]:ToString(), right[i]:ToString(), StringComparison.Ordinal)
                    RETURN FALSE
                ENDIF
            ELSEIF !EqualityComparer<USUAL>.Default:Equals(left[i], right[i])
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PUBLIC METHOD GetHashCode(values AS USUAL[]) AS INT
        IF values == NULL
            RETURN 0
        ENDIF
        LOCAL hash := 17 AS LONG
        FOR LOCAL i := 1 AS INT TO values:Length
            LOCAL componentHash AS INT
            IF UsualType(values[i]) == __UsualType.String
                componentHash := StringComparer.Ordinal:GetHashCode(values[i]:ToString())
            ELSEIF values[i]:IsNumeric
                // Numeric USUAL values can compare equal across CLR numeric
                // types (for example LONG and FLOAT), so hash their common
                // numeric value rather than the backing type's hash code.
                componentHash := Convert.ToDouble(values[i]:Value):GetHashCode()
            ELSE
                componentHash := EqualityComparer<USUAL>.Default:GetHashCode(values[i])
            ENDIF
            hash := (hash * 31 + componentHash) % 2147483647
        NEXT
        RETURN (INT)hash
END CLASS

INTERNAL CLASS SqlEqualityKeyFieldPair
    INTERNAL OuterField AS SqlNameExpressionContext
    INTERNAL InnerField AS SqlNameExpressionContext

    INTERNAL CONSTRUCTOR(outerField AS SqlNameExpressionContext, innerField AS SqlNameExpressionContext)
        SELF:OuterField := outerField
        SELF:InnerField := innerField
        RETURN
END CLASS

/// Runtime switches used by the embedded SQL implementation.
PUBLIC STATIC CLASS EmbeddedSqlRuntimeOptions
    PUBLIC CONST DisableOptimizationsSwitch := "XSharp.VFP.EmbeddedSql.DisableOptimizations" AS STRING
    PUBLIC CONST DisableOutOfScopeJoinWorkAreaCompatibilitySwitch := ;
        "XSharp.VFP.EmbeddedSql.DisableOutOfScopeJoinWorkAreaCompatibility" AS STRING

    PUBLIC STATIC METHOD OptimizationsEnabled() AS LOGIC
        LOCAL disabled := FALSE AS LOGIC
        AppContext.TryGetSwitch(DisableOptimizationsSwitch, OUT disabled)
        RETURN !disabled

    PUBLIC STATIC METHOD OutOfScopeJoinWorkAreaCompatibilityEnabled() AS LOGIC
        LOCAL disabled := FALSE AS LOGIC
        AppContext.TryGetSwitch(DisableOutOfScopeJoinWorkAreaCompatibilitySwitch, OUT disabled)
        RETURN !disabled
END CLASS

INTERNAL CLASS SqlDerivedTableExecution
    INTERNAL SourceIndex AS INT
    INTERNAL Alias AS STRING
    INTERNAL CursorName AS STRING
    INTERNAL OriginalTableName AS STRING
    INTERNAL OriginalAliasTarget AS STRING
    INTERNAL OriginalJoinTableName AS STRING
END CLASS

// -1 is UNKNOWN, 0 is FALSE and 1 is TRUE.
INTERNAL CLASS SqlThreeValuePredicate
    INTERNAL Kind AS STRING
    INTERNAL Op AS XTokenType
    INTERNAL OperatorToken AS XToken
    INTERNAL Left AS SqlThreeValuePredicate
    INTERNAL Right AS SqlThreeValuePredicate
    INTERNAL ValueBlock AS CODEBLOCK
    INTERNAL Subquery AS SqlSubqueryExpressionContext
    INTERNAL Items AS List<SqlThreeValuePredicate>
    INTERNAL FunctionToken AS XToken
    INTERNAL Negated AS LOGIC

    INTERNAL METHOD Value() AS USUAL
        IF SELF:Subquery != NULL .AND. SELF:Subquery:IsScalar()
            RETURN SELF:Subquery:Value
        ENDIF
        IF SELF:ValueBlock != NULL
            RETURN SELF:ValueBlock:Eval()
        ENDIF
        SWITCH SELF:Kind
        CASE "COMPARE"
        CASE "IN"
        CASE "NOT"
        CASE "AND"
        CASE "OR"
        CASE "EXISTS"
        CASE "QUANTIFIED"
            RETURN StateValue(SELF:Evaluate())
        CASE "ISNULL"
            RETURN IsUnknown(SELF:Left:Value())
        CASE "FUNCTION"
            RETURN SELF:EvaluateFunction()
        CASE "ARITHMETIC"
        CASE "PREFIX"
            RETURN SELF:EvaluateMacroOperation()
        END SWITCH
        RETURN NIL

    INTERNAL STATIC METHOD IsUnknown(value AS USUAL) AS LOGIC
        RETURN IsNil(value) .OR. value:IsNull

    INTERNAL STATIC METHOD StateValue(state AS INT) AS USUAL
        IF state < 0
            RETURN USUAL{DBNull.Value}
        ENDIF
        RETURN state == 1

    INTERNAL STATIC METHOD CompareValues(leftValue AS USUAL, rightValue AS USUAL, op AS XTokenType) AS INT
        IF IsUnknown(leftValue) .OR. IsUnknown(rightValue)
            RETURN -1
        ENDIF
        LOCAL matches := FALSE AS LOGIC
        SWITCH op
        CASE XTokenType.EQ
            matches := leftValue = rightValue
        CASE XTokenType.EEQ
            matches := leftValue == rightValue
        CASE XTokenType.NEQ
            matches := leftValue != rightValue
        CASE XTokenType.LT
            matches := leftValue < rightValue
        CASE XTokenType.LTE
            matches := leftValue <= rightValue
        CASE XTokenType.GT
            matches := leftValue > rightValue
        CASE XTokenType.GTE
            matches := leftValue >= rightValue
        END SWITCH
        RETURN IIF(matches, 1, 0)

    INTERNAL STATIC METHOD MembershipState(candidate AS USUAL, values AS IList<USUAL>, negated AS LOGIC) AS INT
        IF values:Count == 0
            RETURN IIF(negated, 1, 0)
        ENDIF
        LOCAL hasNull := FALSE AS LOGIC
        LOCAL found := FALSE AS LOGIC
        FOREACH VAR value IN values
            IF IsUnknown(value)
                hasNull := TRUE
            ELSEIF !IsUnknown(candidate) .AND. candidate = value
                found := TRUE
            ENDIF
        NEXT
        IF IsUnknown(candidate)
            RETURN -1
        ENDIF
        IF found
            RETURN IIF(negated, 0, 1)
        ENDIF
        IF hasNull
            RETURN -1
        ENDIF
        RETURN IIF(negated, 1, 0)

    PRIVATE METHOD EvaluateFunction() AS USUAL
        IF SELF:FunctionToken == NULL
            THROW Error{"SQL function expression has no function token"}
        ENDIF
        VAR source := StringBuilder{}
        source:Append(SELF:FunctionToken:Text)
        source:Append("(")
        FOR LOCAL argumentIndex := 0 AS INT TO SELF:Items:Count - 1
            IF argumentIndex > 0
                source:Append(", ")
            ENDIF
            SqlSubqueryExpressionContext.AppendValue(source, SELF:Items[argumentIndex]:Value())
        NEXT
        source:Append(")")
        LOCAL functionSource := source:ToString() AS STRING
        LOCAL functionEvalBlock := MCompile(functionSource) AS CODEBLOCK
        IF functionEvalBlock == NULL
            THROW Error{"Could not compile SQL function call: " + functionSource}
        ENDIF
        RETURN functionEvalBlock:Eval()

    PRIVATE METHOD EvaluateMacroOperation() AS USUAL
        VAR source := StringBuilder{}
        IF SELF:Kind == "PREFIX"
            IF SELF:OperatorToken == NULL
                THROW Error{"SQL prefix expression has no operator token"}
            ENDIF
            source:Append(SELF:OperatorToken:Text)
            SqlSubqueryExpressionContext.AppendValue(source, SELF:Left:Value())
        ELSE
            IF SELF:OperatorToken == NULL
                THROW Error{"SQL arithmetic expression has no operator token"}
            ENDIF
            SqlSubqueryExpressionContext.AppendValue(source, SELF:Left:Value())
            source:Append(SELF:OperatorToken:Text)
            SqlSubqueryExpressionContext.AppendValue(source, SELF:Right:Value())
        ENDIF
        LOCAL expressionSource := source:ToString() AS STRING
        LOCAL operationEvalBlock := MCompile(expressionSource) AS CODEBLOCK
        IF operationEvalBlock == NULL
            THROW Error{"Could not compile SQL expression: " + expressionSource}
        ENDIF
        RETURN operationEvalBlock:Eval()

    INTERNAL METHOD Evaluate() AS INT
        SWITCH SELF:Kind
        CASE "NOT"
            VAR state := SELF:Left:Evaluate()
            RETURN IIF(state < 0, -1, 1 - state)
        CASE "AND"
            VAR leftState := SELF:Left:Evaluate()
            IF leftState == 0
                RETURN 0
            ENDIF
            VAR rightState := SELF:Right:Evaluate()
            IF rightState == 0
                RETURN 0
            ENDIF
            RETURN IIF(leftState < 0 .OR. rightState < 0, -1, 1)
        CASE "OR"
            VAR leftOrState := SELF:Left:Evaluate()
            IF leftOrState == 1
                RETURN 1
            ENDIF
            VAR rightOrState := SELF:Right:Evaluate()
            IF rightOrState == 1
                RETURN 1
            ENDIF
            RETURN IIF(leftOrState < 0 .OR. rightOrState < 0, -1, 0)
        CASE "EXISTS"
            RETURN IIF(SELF:Subquery:HasRows, 1, 0)
        CASE "COMPARE"
            VAR leftValue := SELF:Left:Value()
            VAR rightValue := SELF:Right:Value()
            RETURN CompareValues(leftValue, rightValue, SELF:Op)
        CASE "IN"
            VAR candidate := SELF:Left:Value()
            LOCAL itemCount AS INT
            IF SELF:Subquery != NULL
                itemCount := SELF:Subquery:Values:Count
            ELSE
                itemCount := SELF:Items:Count
            ENDIF
            VAR values := List<USUAL>{}
            FOR LOCAL i := 0 AS INT TO itemCount - 1
                IF SELF:Subquery != NULL
                    values:Add(SELF:Subquery:Values[i])
                ELSE
                    // Function arguments are evaluated once, in source order.
                    // Do not skip list expressions after a NULL or a match.
                    values:Add(SELF:Items[i]:Value())
                ENDIF
            NEXT
            RETURN MembershipState(candidate, values, SELF:Negated)
        CASE "QUANTIFIED"
            VAR leftValue := SELF:Left:Value()
            LOCAL hasUnknown := FALSE AS LOGIC
            FOREACH VAR rightValue IN SELF:Subquery:Values
                IF IsUnknown(leftValue) .OR. IsUnknown(rightValue)
                    hasUnknown := TRUE
                    LOOP
                ENDIF
                LOCAL matches := FALSE AS LOGIC
                SWITCH SELF:Op
                CASE XTokenType.EQ
                    matches := leftValue = rightValue
                CASE XTokenType.EEQ
                    matches := leftValue == rightValue
                CASE XTokenType.NEQ
                    matches := leftValue != rightValue
                CASE XTokenType.LT
                    matches := leftValue < rightValue
                CASE XTokenType.LTE
                    matches := leftValue <= rightValue
                CASE XTokenType.GT
                    matches := leftValue > rightValue
                CASE XTokenType.GTE
                    matches := leftValue >= rightValue
                END SWITCH
                IF SELF:Subquery:LeadingToken:Type == XTokenType.ALL .AND. !matches
                    RETURN 0
                ELSEIF SELF:Subquery:LeadingToken:Type != XTokenType.ALL .AND. matches
                    RETURN 1
                ENDIF
            NEXT
            IF hasUnknown
                RETURN -1
            ENDIF
            RETURN IIF(SELF:Subquery:LeadingToken:Type == XTokenType.ALL, 1, 0)
        CASE "BOOL"
        CASE "VALUE"
        CASE "FUNCTION"
        CASE "ARITHMETIC"
        CASE "PREFIX"
            VAR boolValue := SELF:Value()
            IF IsUnknown(boolValue)
                RETURN -1
            ENDIF
            RETURN IIF((LOGIC)boolValue, 1, 0)
        CASE "ISNULL"
            RETURN IIF(IsUnknown(SELF:Left:Value()), 1, 0)
        END SWITCH
        THROW Error{"Unsupported SQL predicate"}
END CLASS

INTERNAL CLASS SqlCorrelatedInPlan
    PRIVATE _outerValueCodeBlock AS CODEBLOCK
    PRIVATE _outerKeyCodeBlocks AS IList<CODEBLOCK>
    PRIVATE _innerValues AS Dictionary<USUAL[],Dictionary<USUAL[],BYTE>>
    PRIVATE _isNegated AS LOGIC

    INTERNAL CONSTRUCTOR(outerValueCodeBlock AS CODEBLOCK, outerKeyCodeBlocks AS IList<CODEBLOCK>, ;
        innerValues AS Dictionary<USUAL[],Dictionary<USUAL[],BYTE>>, isNegated AS LOGIC)
        SELF:_outerValueCodeBlock := outerValueCodeBlock
        SELF:_outerKeyCodeBlocks := outerKeyCodeBlocks
        SELF:_innerValues := innerValues
        SELF:_isNegated := isNegated
        RETURN

    INTERNAL METHOD Matches() AS LOGIC
        LOCAL outerValue := (USUAL)SELF:_outerValueCodeBlock:Eval() AS USUAL
        LOCAL found := FALSE AS LOGIC
        LOCAL outerKey := USUAL[]{SELF:_outerKeyCodeBlocks:Count} AS USUAL[]
        LOCAL hasNullKey := FALSE AS LOGIC
        FOR LOCAL keyIndex := 1 AS INT TO SELF:_outerKeyCodeBlocks:Count
            outerKey[keyIndex] := (USUAL)SELF:_outerKeyCodeBlocks[keyIndex-1]:Eval()
            IF outerKey[keyIndex]:IsNull
                hasNullKey := TRUE
                EXIT
            ENDIF
        NEXT
        IF !hasNullKey .AND. !outerValue:IsNull
            LOCAL innerSet AS Dictionary<USUAL[],BYTE>
            IF SELF:_innerValues:TryGetValue(outerKey, OUT innerSet)
                found := innerSet:ContainsKey(USUAL[]{outerValue})
            ENDIF
        ENDIF
        // A NULL correlation component makes the correlated equality return no
        // rows. NOT IN therefore complements the empty result set as before.
        RETURN IIF(SELF:_isNegated, !found, found)
END CLASS

INTERNAL CLASS SqlHashJoinCursor
    PRIVATE _outerTable AS STRING
    PRIVATE _outerKeyCodeBlocks AS IList<CODEBLOCK>
    PRIVATE _keyBuckets AS Dictionary<USUAL[],List<LONG>>
    PRIVATE _currentBucket AS List<LONG>
    PRIVATE _bucketIndex AS INT
    PRIVATE _currentOuterRecNo AS LONG
    PRIVATE _started AS LOGIC

    INTERNAL CONSTRUCTOR(outerTable AS STRING, outerKeyCodeBlocks AS IList<CODEBLOCK>, ;
        keyBuckets AS Dictionary<USUAL[],List<LONG>>)
        SELF:_outerTable := outerTable
        SELF:_outerKeyCodeBlocks := outerKeyCodeBlocks
        SELF:_keyBuckets := keyBuckets
        SELF:_currentBucket := NULL
        SELF:_bucketIndex := 0
        SELF:_currentOuterRecNo := 0
        SELF:_started := FALSE
        RETURN

    INTERNAL METHOD MoveNext(outerRecNo OUT LONG, innerRecNo OUT LONG) AS LOGIC
        outerRecNo := 0
        innerRecNo := 0
        DO WHILE TRUE
            IF SELF:_currentBucket != NULL .AND. SELF:_bucketIndex < SELF:_currentBucket:Count
                outerRecNo := SELF:_currentOuterRecNo
                innerRecNo := SELF:_currentBucket[SELF:_bucketIndex]
                SELF:_bucketIndex++
                RETURN TRUE
            ENDIF

            IF SELF:_started
                (SELF:_outerTable)->DbSkip(1)
            ELSE
                (SELF:_outerTable)->DbGoTop()
                SELF:_started := TRUE
            ENDIF
            IF (SELF:_outerTable)->Eof()
                RETURN FALSE
            ENDIF

            SELF:_currentOuterRecNo := (LONG)(SELF:_outerTable)->RecNo()
            VAR keyValue := USUAL[]{SELF:_outerKeyCodeBlocks:Count}
            SELF:_currentBucket := NULL
            SELF:_bucketIndex := 0
            LOCAL hasNullKey := FALSE AS LOGIC
            FOR LOCAL keyIndex := 1 AS INT TO SELF:_outerKeyCodeBlocks:Count
                keyValue[keyIndex] := (USUAL)SELF:_outerKeyCodeBlocks[keyIndex-1]:Eval()
                IF keyValue[keyIndex]:IsNull
                    hasNullKey := TRUE
                    EXIT
                ENDIF
            NEXT
            IF !hasNullKey
                SELF:_keyBuckets:TryGetValue(keyValue, OUT SELF:_currentBucket)
            ENDIF
        ENDDO
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD CollectAggregates(expression AS SqlExpressionContext, aggregates AS List<SqlAggregateExpressionContext>, insideAggregate := FALSE AS LOGIC) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlAggregateExpressionContext VAR aggregate
            IF insideAggregate
                THROW Error{"Nested aggregate functions are not supported"}
            ENDIF
            IF !aggregates:Contains(aggregate)
                aggregates:Add(aggregate)
            ENDIF
            IF aggregate:Argument != NULL
                CollectAggregates(aggregate:Argument, aggregates, TRUE)
            ENDIF
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR child IN composite:Exprs
                CollectAggregates(child, aggregates, insideAggregate)
            NEXT
        ELSEIF expression IS SqlParenExpressionContext VAR parenthesized
            CollectAggregates(parenthesized:Expr, aggregates, insideAggregate)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            CollectAggregates(binary:Left, aggregates, insideAggregate)
            CollectAggregates(binary:Right, aggregates, insideAggregate)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            CollectAggregates(prefix:Expr, aggregates, insideAggregate)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD AggregateLiteral(value AS USUAL) AS STRING
        IF value:IsNull
            RETURN "NIL"
        ENDIF
        SWITCH UsualType(value)
        CASE __UsualType.String
        CASE __UsualType.Memo
            RETURN Chr(34) + value:ToString():Replace(Chr(34), Chr(34) + Chr(34)) + Chr(34)
        CASE __UsualType.Logic
            RETURN IIF((LOGIC)value, ".T.", ".F.")
        CASE __UsualType.Date
            RETURN "CTOD(" + Chr(34) + value:ToString():Replace(Chr(34), Chr(34) + Chr(34)) + Chr(34) + ")"
        OTHERWISE
            RETURN value:ToString():Replace(",", ".")
        END SWITCH

    PRIVATE STATIC METHOD GroupKey(groupValues AS USUAL[]) AS STRING
        VAR key := StringBuilder{}
        FOR LOCAL i := 1 AS INT TO groupValues:Length
            VAR value := groupValues[i]
            VAR textValue := IIF(value:IsNull, "", value:ToString())
            IF UsualType(value) == __UsualType.String
                textValue := AllTrim(textValue):ToUpperInvariant()
            ELSEIF !value:IsNull .AND. IsAggregateNumeric(value)
                textValue := ((FLOAT)value):ToString("R", System.Globalization.CultureInfo.InvariantCulture)
            ENDIF
            key:Append(UsualType(value):ToString())
            key:Append(":")
            key:Append(textValue:Length)
            key:Append(":")
            key:Append(textValue)
            key:Append("|")
        NEXT
        RETURN key:ToString()

    PRIVATE STATIC METHOD IsAggregateNumeric(value AS USUAL) AS LOGIC
        SWITCH UsualType(value)
        CASE __UsualType.Long
        CASE __UsualType.Float
        CASE __UsualType.Fixed
        CASE __UsualType.Byte
        CASE __UsualType.ShortInt
        CASE __UsualType.Word
        CASE __UsualType.DWord
        CASE __UsualType.Real4
        CASE __UsualType.Real8
        CASE __UsualType.Int64
        CASE __UsualType.UInt64
        CASE __UsualType.Decimal
        CASE __UsualType.Currency
            RETURN TRUE
        OTHERWISE
            RETURN FALSE
        END SWITCH

    PRIVATE STATIC METHOD UpdateAggregate(state AS SqlAggregateState, value AS USUAL, isStar AS LOGIC) AS VOID
        IF state:FunctionType == XTokenType.COUNT .OR. state:FunctionType == XTokenType.CNT
            IF isStar .OR. !value:IsNull
                state:Count++
            ENDIF
            RETURN
        ENDIF
        IF value:IsNull
            RETURN
        ENDIF
        VAR valueType := UsualType(value)
        IF state:FunctionType == XTokenType.SUM .OR. state:FunctionType == XTokenType.AVG
            SWITCH valueType
            CASE __UsualType.Long
            CASE __UsualType.Float
            CASE __UsualType.Fixed
            CASE __UsualType.Byte
            CASE __UsualType.ShortInt
            CASE __UsualType.Word
            CASE __UsualType.DWord
            CASE __UsualType.Real4
            CASE __UsualType.Real8
            CASE __UsualType.Int64
            CASE __UsualType.UInt64
            CASE __UsualType.Decimal
            CASE __UsualType.Currency
                state:NumericTotal += (FLOAT)value
                state:Count++
            OTHERWISE
                THROW Error{i"{state:FunctionType} requires a numeric expression"}
            END SWITCH
            RETURN
        ENDIF
        IF !state:HasValue
            state:Value := value
            state:HasValue := TRUE
            RETURN
        ENDIF
        VAR comparison := value:CompareTo(state:Value)
        IF (state:FunctionType == XTokenType.MIN .AND. comparison < 0) .OR. ;
           (state:FunctionType == XTokenType.MAX .AND. comparison > 0)
            state:Value := value
        ENDIF
        state:Count++
        RETURN

    PRIVATE STATIC METHOD AggregateValue(aggregate AS SqlAggregateExpressionContext, group AS SqlAggregateGroup) AS USUAL
        VAR state := group:States[aggregate]
        IF group:InputCount == 0
            RETURN NIL
        ENDIF
        SWITCH state:FunctionType
        CASE XTokenType.COUNT
        CASE XTokenType.CNT
            RETURN state:Count
        CASE XTokenType.SUM
            IF state:Count == 0
                RETURN NIL
            ENDIF
            RETURN state:NumericTotal
        CASE XTokenType.AVG
            IF state:Count == 0
                RETURN NIL
            ENDIF
            RETURN state:NumericTotal / state:Count
        CASE XTokenType.MIN
        CASE XTokenType.MAX
            IF !state:HasValue
                RETURN NIL
            ENDIF
            RETURN state:Value
        OTHERWISE
            THROW Error{"Unsupported aggregate function: " + state:FunctionType:ToString()}
        END SWITCH

    PRIVATE STATIC METHOD GroupExpressionValue(expression AS SqlExpressionContext, selectCtx AS FoxSelectContext, ;
        group AS SqlAggregateGroup, aggregates AS IList<SqlAggregateExpressionContext>, ;
        groupExpressions AS IList<SqlExpressionContext>) AS STRING
        FOR LOCAL groupIndex := 0 AS INT TO groupExpressions:Count - 1
            IF expression:ToResolvedString(selectCtx:TableAliases):Equals( ;
               groupExpressions[groupIndex]:ToResolvedString(selectCtx:TableAliases), StringComparison.OrdinalIgnoreCase)
                RETURN AggregateLiteral(group:KeyValues[groupIndex+1])
            ENDIF
        NEXT
        IF expression IS SqlAggregateExpressionContext VAR aggregate
            RETURN AggregateLiteral(AggregateValue(aggregate, group))
        ENDIF
        IF expression IS SqlFunctionCallExpressionContext VAR functionCall
            VAR functionArguments := List<STRING>{}
            FOREACH VAR argument IN functionCall:Exprs
                functionArguments:Add(GroupExpressionValue(argument, selectCtx, group, aggregates, groupExpressions))
            NEXT
            RETURN functionCall:FunctionToken:Text + "(" + String.Join(", ", functionArguments) + ")"
        ENDIF
        IF expression IS SqlNameExpressionContext VAR name
            FOR LOCAL selectIndex := 0 AS INT TO selectCtx:FieldSelectionList:Count - 1
                IF !String.IsNullOrEmpty(selectCtx:FieldSelectionList[selectIndex]:Alias) .AND. ;
                   name:Name:Equals(selectCtx:FieldSelectionList[selectIndex]:Alias, StringComparison.OrdinalIgnoreCase)
                    FOR LOCAL groupIndex := 0 AS INT TO groupExpressions:Count - 1
                        IF selectCtx:FieldSelectionList[selectIndex]:Expression:ToResolvedString(selectCtx:TableAliases):Equals( ;
                           groupExpressions[groupIndex]:ToResolvedString(selectCtx:TableAliases), StringComparison.OrdinalIgnoreCase)
                            RETURN AggregateLiteral(group:KeyValues[groupIndex+1])
                        ENDIF
                    NEXT
                    RETURN GroupExpressionValue(selectCtx:FieldSelectionList[selectIndex]:Expression, ;
                        selectCtx, group, aggregates, groupExpressions)
                ENDIF
            NEXT
            FOR LOCAL i := 0 AS INT TO groupExpressions:Count - 1
                IF groupExpressions[i] IS SqlNameExpressionContext VAR groupName
                    IF name:Name:Equals(groupName:Name, StringComparison.OrdinalIgnoreCase) .AND. ;
                       (String.IsNullOrEmpty(name:Table) .OR. String.IsNullOrEmpty(groupName:Table) .OR. ;
                        name:Table:Equals(groupName:Table, StringComparison.OrdinalIgnoreCase))
                        RETURN AggregateLiteral(group:KeyValues[i+1])
                    ENDIF
                ENDIF
                IF groupExpressions[i]:ToString():Equals(name:Name, StringComparison.OrdinalIgnoreCase) .AND. ;
                   i < selectCtx:SelectList:Count
                    RETURN AggregateLiteral(group:KeyValues[i+1])
                ENDIF
                IF i < selectCtx:FieldSelectionList:Count .AND. ;
                   !String.IsNullOrEmpty(selectCtx:FieldSelectionList[i]:Alias) .AND. ;
                   name:Name:Equals(selectCtx:FieldSelectionList[i]:Alias, StringComparison.OrdinalIgnoreCase)
                    RETURN AggregateLiteral(group:KeyValues[i+1])
                ENDIF
            NEXT
            THROW Error{"Column '" + name:Name + "' must appear in GROUP BY or be used in an aggregate"}
        ENDIF
        IF expression IS SqlCompositeExpressionContext VAR composite
            VAR sb := StringBuilder{}
            FOREACH VAR child IN composite:Exprs
                sb:Append(GroupExpressionValue(child, selectCtx, group, aggregates, groupExpressions))
            NEXT
            RETURN sb:ToString()
        ENDIF
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN "(" + GroupExpressionValue(paren:Expr, selectCtx, group, aggregates, groupExpressions) + ")"
        ENDIF
        IF expression IS SqlBinaryExpressionContext VAR binary
            RETURN GroupExpressionValue(binary:Left, selectCtx, group, aggregates, groupExpressions) + ;
                binary:Op:Leadingws + binary:Op:Text + ;
                GroupExpressionValue(binary:Right, selectCtx, group, aggregates, groupExpressions)
        ENDIF
        IF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN prefix:Op:Text + GroupExpressionValue(prefix:Expr, selectCtx, group, aggregates, groupExpressions)
        ENDIF
        RETURN expression:ToResolvedString(selectCtx:TableAliases)

    PRIVATE STATIC METHOD ResolveGroupItem(groupItem AS SqlExpressionContext, selectCtx AS FoxSelectContext) AS SqlExpressionContext
        IF groupItem IS SqlLiteralExpressionContext VAR literal .AND. ;
           literal:Token:Type == XTokenType.NUMERIC_CONST
            IF Int32.TryParse(literal:Token:Text, OUT VAR ordinal)
                IF ordinal < 1 .OR. ordinal > selectCtx:SelectList:Count
                    THROW Error{"GROUP BY ordinal is outside the SELECT list"}
                ENDIF
                RETURN selectCtx:SelectList[ordinal-1]
            ENDIF
        ENDIF
        IF groupItem IS SqlNameExpressionContext VAR aliasName
            FOR LOCAL i := 0 AS INT TO selectCtx:FieldSelectionList:Count - 1
                IF !String.IsNullOrEmpty(selectCtx:FieldSelectionList[i]:Alias) .AND. ;
                   aliasName:Name:Equals(selectCtx:FieldSelectionList[i]:Alias, StringComparison.OrdinalIgnoreCase)
                    RETURN selectCtx:FieldSelectionList[i]:Expression
                ENDIF
            NEXT
        ENDIF
        RETURN groupItem

    PRIVATE STATIC METHOD EvaluateGroupedExpression(expression AS SqlExpressionContext, selectCtx AS FoxSelectContext, ;
        group AS SqlAggregateGroup, aggregates AS List<SqlAggregateExpressionContext>, ;
        groupExpressions AS IList<SqlExpressionContext>) AS USUAL
        IF group:InputCount == 0
            RETURN NIL
        ENDIF
        IF expression IS SqlAggregateExpressionContext VAR aggregate
            RETURN AggregateValue(aggregate, group)
        ENDIF
        FOR LOCAL i := 0 AS INT TO groupExpressions:Count - 1
            IF expression:ToResolvedString(selectCtx:TableAliases):Equals( ;
               groupExpressions[i]:ToResolvedString(selectCtx:TableAliases), StringComparison.OrdinalIgnoreCase)
                RETURN group:KeyValues[i+1]
            ENDIF
        NEXT
        IF ContainsSqlNullSensitiveExpression(expression)
            VAR evaluator := BuildThreeValuePredicate(expression, selectCtx:TableAliases, ;
                selectCtx, group, aggregates, groupExpressions)
            RETURN evaluator:Value()
        ENDIF
        VAR source := GroupExpressionValue(expression, selectCtx, group, aggregates, groupExpressions)
        VAR groupEvalBlock := MCompile(source)
        IF groupEvalBlock == NULL
            THROW Error{"Could not compile grouped expression: " + source}
        ENDIF
        RETURN groupEvalBlock:Eval()

    PRIVATE STATIC METHOD UpdateGroup(group AS SqlAggregateGroup, aggregates AS List<SqlAggregateExpressionContext>, ;
        aggregateCodeBlocks AS Dictionary<SqlAggregateExpressionContext,SqlThreeValuePredicate>) AS VOID
        group:InputCount++
        FOREACH VAR aggregate IN aggregates
            LOCAL value AS USUAL
            IF aggregate:IsStar
                value := NIL
            ELSE
                value := aggregateCodeBlocks[aggregate]:Value()
            ENDIF
            UpdateAggregate(group:States[aggregate], value, aggregate:IsStar)
        NEXT
        RETURN

    PRIVATE STATIC METHOD PositionAggregateGroupSources(selectCtx AS FoxSelectContext, group AS SqlAggregateGroup) AS VOID
        IF group:SourceRecordNumbers == NULL .OR. group:SourceRecordNumbers:Length != selectCtx:TableList:Count
            RETURN
        ENDIF
        FOR LOCAL sourceIndex := 0 AS INT TO selectCtx:TableList:Count - 1
            DbGoto(group:SourceRecordNumbers[sourceIndex+1], selectCtx:TableList[sourceIndex])
        NEXT
        RETURN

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

    PRIVATE STATIC METHOD SqlOptimizationsEnabled() AS LOGIC
        RETURN EmbeddedSqlRuntimeOptions.OptimizationsEnabled()

    STATIC METHOD ParseSqlSelect(sCommand as STRING) AS FoxSelectContext
        LOCAL selectCtx := ParseSqlSelectDefinition(sCommand) AS FoxSelectContext
        ExpandDatabaseViews(selectCtx, HashSet<STRING>{StringComparer.OrdinalIgnoreCase})
        RETURN selectCtx

    PRIVATE STATIC METHOD ParseSqlSelectDefinition(sCommand AS STRING) AS FoxSelectContext
        VAR lexer := XSqlLexer{sCommand}
        VAR tokens := lexer:AllTokens()
        var parser := SQLParser{XTokenList{tokens}}
        var selectCtx := FoxSelectContext{}
        IF ! parser:ParseSelectStatement(out selectCtx)
            THROW Error{"Syntax error in SELECT command: "+parser:Error+CRLF+sCommand}
        ENDIF
        RETURN selectCtx

    PRIVATE STATIC METHOD ExpandDatabaseViews(selectCtx AS FoxSelectContext, viewStack AS HashSet<STRING>) AS VOID
        LOCAL database := XSharp.RDD.DbcManager.ActiveDatabase AS XSharp.RDD.DbcDatabase
        IF database == NULL .OR. selectCtx == NULL
            RETURN
        ENDIF
        FOR LOCAL tableIndex := 0 AS INT TO selectCtx:TableList:Count - 1
            LOCAL sourceName := (STRING)selectCtx:TableList[tableIndex] AS STRING
            LOCAL view := database:FindView(sourceName) AS XSharp.RDD.DbcView
            IF view == NULL
                LOOP
            ENDIF
            LOCAL viewAlias := sourceName AS STRING
            FOREACH VAR aliasEntry IN selectCtx:TableAliases
                IF String.Equals(aliasEntry:Value, sourceName, StringComparison.OrdinalIgnoreCase)
                    viewAlias := aliasEntry:Key
                    EXIT
                ENDIF
            NEXT
            LOCAL viewSql := view:Properties:GetValue<STRING>(XSharp.RDD.DatabasePropertyType.SQL) AS STRING
            IF String.IsNullOrWhiteSpace(viewSql)
                THROW Error{"View has no stored SELECT definition: " + sourceName}
            ENDIF
            IF !viewStack:Add(sourceName)
                THROW Error{"Circular view reference detected: " + sourceName}
            ENDIF
            LOCAL viewContext := ParseSqlSelectDefinition(viewSql) AS FoxSelectContext
            ExpandDatabaseViews(viewContext, viewStack)
            viewStack:Remove(sourceName)
            selectCtx:TableList[tableIndex] := viewAlias
            selectCtx:TableAliases[viewAlias] := viewAlias
            selectCtx:DerivedTables[viewAlias] := viewContext
            IF tableIndex > 0 .AND. tableIndex - 1 < selectCtx:Joins:Count
                selectCtx:Joins[tableIndex - 1]:TableName := viewAlias
            ENDIF
        NEXT
        IF selectCtx:UnionBranches != NULL
            FOREACH VAR branch IN selectCtx:UnionBranches
                ExpandDatabaseViews(branch, viewStack)
            NEXT
        ENDIF
        IF selectCtx:DerivedTables != NULL
            FOREACH VAR derived IN selectCtx:DerivedTables:Values
                ExpandDatabaseViews(derived, viewStack)
            NEXT
        ENDIF
        RETURN

    // Prepare the subset of SQL predicates currently supported by DELETE.
    // Keeping subquery execution and membership pruning here reuses SELECT's
    // semantics and optimizer rather than adding a second IN implementation.
    INTERNAL STATIC METHOD PrepareDeleteInPredicate(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, tableName AS STRING, candidateRows OUT List<LONG>) AS SqlThreeValuePredicate
        candidateRows := NULL
        IF ! (expression IS SqlSubqueryExpressionContext VAR inExpression) .OR. ;
           !inExpression:IsIn() .OR. inExpression:IsNegated
            THROW Error{"DELETE currently supports only a positive IN (SELECT ...) predicate"}
        ENDIF
        IF HasExternalSubqueryReference(inExpression:Subquery)
            THROW Error{"Correlated DELETE IN subqueries are not supported yet"}
        ENDIF

        PrepareSubqueryExpression(expression, aliases)
        VAR predicate := BuildThreeValuePredicate(expression, aliases)
        IF SqlOptimizationsEnabled() .AND. IsSafeMembershipRemainder(expression, aliases, FALSE)
            VAR candidate := FindMembershipCandidate(expression, aliases, tableName)
            IF candidate != NULL
                candidateRows := BuildMembershipCandidates(candidate, aliases, tableName)
            ENDIF
        ENDIF
        RETURN predicate

    PRIVATE STATIC METHOD IsCountOnlyProjection(expression AS SqlExpressionContext) AS LOGIC
        IF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN aggregateExpression:FunctionToken:Type == XTokenType.COUNT .OR. ;
                   aggregateExpression:FunctionToken:Type == XTokenType.CNT
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN IsCountOnlyProjection(parenExpression:Expr)
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD PrepareSubqueryExpression(expression AS SqlExpressionContext, ;
        outerTableAliases := NULL AS Dictionary<STRING,STRING>, deferCorrelated := FALSE AS LOGIC, ;
        refreshCorrelated := FALSE AS LOGIC, ;
        scalarMemos := NULL AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            VAR scalarQuery := scalarExpression:Subquery
            LOCAL scalarCorrelated := HasExternalSubqueryReference(scalarQuery) AS LOGIC
            IF refreshCorrelated .AND. !scalarCorrelated .AND. scalarExpression:IsPrepared
                RETURN
            ENDIF
            IF scalarCorrelated .AND. (outerTableAliases == NULL .OR. ;
               HasUnsupportedSubqueryCorrelation(scalarQuery, outerTableAliases))
                THROW Error{"Only references to the immediate outer query in a scalar subquery WHERE clause are supported"}
            ENDIF
            IF scalarQuery:SelectList:Count != 1
                THROW Error{"Scalar subquery must return exactly one column"}
            ENDIF
            IF scalarCorrelated .AND. deferCorrelated
                scalarExpression:Value := NULL
                IF scalarExpression:ResultFieldDefinition == NULL
                    scalarExpression:ResultFieldDefinition := InferCorrelatedScalarResultFieldDefinition(scalarQuery)
                ENDIF
                IF SqlOptimizationsEnabled() .AND. scalarMemos != NULL .AND. ;
                   !scalarMemos:ContainsKey(scalarExpression)
                    VAR deferredMemo := TryCreateCorrelatedScalarMemo(scalarQuery, outerTableAliases)
                    IF deferredMemo != NULL
                        scalarMemos[scalarExpression] := deferredMemo
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCachePlans)
                    ENDIF
                ENDIF
                scalarExpression:IsPrepared := TRUE
                RETURN
            ENDIF
            LOCAL scalarMemo := NULL AS SqlCorrelatedScalarMemo
            LOCAL scalarMemoKey := USUAL[]{1} AS USUAL[]
            LOCAL useScalarMemo := FALSE AS LOGIC
            IF scalarMemos != NULL
                useScalarMemo := scalarMemos:TryGetValue(scalarExpression, OUT scalarMemo)
            ENDIF
            IF useScalarMemo
                scalarMemoKey := USUAL[]{scalarMemo:OuterValueCodeBlocks:Count}
                LOCAL hasNullScalarKey := FALSE AS LOGIC
                FOR LOCAL keyIndex := 1 AS INT TO scalarMemo:OuterValueCodeBlocks:Count
                    scalarMemoKey[keyIndex] := (USUAL)scalarMemo:OuterValueCodeBlocks[keyIndex-1]:Eval()
                    IF scalarMemoKey[keyIndex]:IsNull
                        hasNullScalarKey := TRUE
                        EXIT
                    ENDIF
                NEXT
                IF hasNullScalarKey
                    // A NULL equality key cannot match an inner row. An
                    // ungrouped COUNT therefore returns zero; other scalar
                    // queries with no matching row return NULL.
                    IF IsCountOnlyProjection(scalarQuery:SelectList[0])
                        scalarExpression:Value := 0
                    ELSE
                        scalarExpression:Value := NULL
                    ENDIF
                    scalarExpression:IsPrepared := TRUE
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarNullKeys)
                    RETURN
                ENDIF
                LOCAL memoValue AS USUAL
                IF scalarMemo:Values:TryGetValue(scalarMemoKey, OUT memoValue)
                    scalarExpression:Value := memoValue
                    scalarExpression:IsPrepared := TRUE
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedScalarCacheHits)
                    RETURN
                ENDIF
            ENDIF
            LOCAL scalarAlias := "SQ" + Guid.NewGuid():ToString("N"):Substring(0, 8) AS STRING
            LOCAL savedScalarArea := VoDbGetSelect() AS DWORD
            LOCAL previousScalarTarget := scalarQuery:TargetCursor AS STRING
            LOCAL addedScalarAliases := List<STRING>{} AS List<STRING>
            scalarExpression:IsPrepared := FALSE
            TRY
                scalarQuery:TargetCursor := scalarAlias
                IF scalarCorrelated
                    FOREACH VAR outerAlias IN outerTableAliases
                        IF !scalarQuery:TableAliases:ContainsKey(outerAlias:Key)
                            scalarQuery:TableAliases[outerAlias:Key] := outerAlias:Value
                            addedScalarAliases:Add(outerAlias:Key)
                        ENDIF
                    NEXT
                ENDIF
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ScalarExecutions)
                ExecuteSelect(scalarQuery)
                IF !Used(scalarAlias) .OR. (scalarAlias)->FCount() != 1
                    THROW Error{"Scalar subquery must return exactly one column"}
                ENDIF
                scalarExpression:ResultFieldDefinition := (scalarAlias)->DbStruct()[1]
                (scalarAlias)->DbGoTop()
                scalarExpression:Value := NULL
                IF !(scalarAlias)->Eof()
                    scalarExpression:Value := (USUAL)(scalarAlias)->FieldGet(1)
                    (scalarAlias)->DbSkip(1)
                    IF !(scalarAlias)->Eof()
                        THROW Error{"Scalar subquery returned more than one record"}
                    ENDIF
                ENDIF
                scalarExpression:IsPrepared := TRUE
                IF useScalarMemo
                    scalarMemo:Values[scalarMemoKey] := scalarExpression:Value
                ENDIF
            FINALLY
                scalarQuery:TargetCursor := previousScalarTarget
                FOREACH VAR outerAlias IN addedScalarAliases
                    scalarQuery:TableAliases:Remove(outerAlias)
                NEXT
                IF Used(scalarAlias)
                    (scalarAlias)->DbCloseArea()
                ENDIF
                IF savedScalarArea > 0
                    DbSelectArea(savedScalarArea)
                ENDIF
            END TRY
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR existsExpression .AND. existsExpression:IsExists()
            VAR existsQuery := existsExpression:Subquery
            VAR existsAggregates := List<SqlAggregateExpressionContext>{}
            FOREACH VAR selectedExpression IN existsQuery:SelectList
                CollectAggregates(selectedExpression, existsAggregates)
            NEXT
            IF existsAggregates:Count > 0
                THROW Error{"Aggregate expressions in EXISTS subqueries are not supported"}
            ENDIF
            LOCAL existsCorrelated := HasExternalSubqueryReference(existsQuery) AS LOGIC
            IF refreshCorrelated .AND. !existsCorrelated .AND. existsExpression:IsPrepared
                RETURN
            ENDIF
            IF existsCorrelated .AND. (outerTableAliases == NULL .OR. ;
               HasUnsupportedSubqueryCorrelation(existsQuery, outerTableAliases))
                THROW Error{"Only references to the immediate outer query in an EXISTS subquery WHERE clause are supported"}
            ENDIF
            IF existsCorrelated .AND. deferCorrelated
                existsExpression:HasRows := FALSE
                existsExpression:IsPrepared := TRUE
                RETURN
            ENDIF
            LOCAL existsAlias := "SQ" + Guid.NewGuid():ToString("N"):Substring(0, 8) AS STRING
            LOCAL savedExistsArea := VoDbGetSelect() AS DWORD
            LOCAL addedExistsAliases := List<STRING>{} AS List<STRING>
            LOCAL previousTarget := existsQuery:TargetCursor AS STRING
            existsExpression:IsPrepared := FALSE
            TRY
                existsQuery:TargetCursor := existsAlias
                IF existsCorrelated
                    FOREACH VAR outerAlias IN outerTableAliases
                        IF !existsQuery:TableAliases:ContainsKey(outerAlias:Key)
                            existsQuery:TableAliases[outerAlias:Key] := outerAlias:Value
                            addedExistsAliases:Add(outerAlias:Key)
                        ENDIF
                    NEXT
                ENDIF
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ExistsExecutions)
                ExecuteSelect(existsQuery)
                IF !Used(existsAlias)
                    THROW Error{"EXISTS subquery did not produce a result cursor"}
                ENDIF
                (existsAlias)->DbGoTop()
                existsExpression:HasRows := !(existsAlias)->Eof()
                existsExpression:IsPrepared := TRUE
            FINALLY
                existsQuery:TargetCursor := previousTarget
                FOREACH VAR outerAlias IN addedExistsAliases
                    existsQuery:TableAliases:Remove(outerAlias)
                NEXT
                IF Used(existsAlias)
                    (existsAlias)->DbCloseArea()
                ENDIF
                IF savedExistsArea > 0
                    DbSelectArea(savedExistsArea)
                ENDIF
            END TRY
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            VAR subquery := inExpression:Subquery
            LOCAL isCorrelated := HasExternalSubqueryReference(subquery) AS LOGIC
            IF refreshCorrelated .AND. !isCorrelated .AND. inExpression:IsPrepared
                RETURN
            ENDIF
            IF isCorrelated
                IF outerTableAliases == NULL .OR. HasUnsupportedSubqueryCorrelation(subquery, outerTableAliases)
                    THROW Error{"Only references to the immediate outer query in an IN subquery WHERE clause are supported"}
                ENDIF
                IF deferCorrelated
                    inExpression:Values := List<USUAL>{}
                    inExpression:IsPrepared := TRUE
                    RETURN
                ENDIF
            ENDIF
            IF subquery:SelectList:Count != 1
                THROW Error{"IN subquery must return exactly one column"}
            ENDIF
            LOCAL alias := "SQ" + Guid.NewGuid():ToString("N"):Substring(0, 8) AS STRING
            LOCAL previousInTarget := subquery:TargetCursor AS STRING
            subquery:TargetCursor := alias
            VAR savedArea := VoDbGetSelect()
            LOCAL addedOuterAliases := List<STRING>{} AS List<STRING>
            inExpression:IsPrepared := FALSE
            TRY
                // Correlated names are lexical references, not additional FROM
                // sources. Add their parent alias mappings only while resolving
                // and executing this inner SELECT.
                IF isCorrelated
                    FOREACH VAR outerAlias IN outerTableAliases
                        IF !subquery:TableAliases:ContainsKey(outerAlias:Key)
                            subquery:TableAliases[outerAlias:Key] := outerAlias:Value
                            addedOuterAliases:Add(outerAlias:Key)
                        ENDIF
                    NEXT
                ENDIF
                ExecuteSelect(subquery)
                IF !Used(alias)
                    THROW Error{"IN subquery did not produce a result cursor"}
                ENDIF
                IF (alias)->FCount() != 1
                    THROW Error{"IN subquery must return exactly one column"}
                ENDIF
                VAR values := List<USUAL>{}
                (alias)->DbGoTop()
                DO WHILE !(alias)->Eof()
                    values:Add((USUAL)(alias)->FieldGet(1))
                    (alias)->DbSkip(1)
                ENDDO
                inExpression:Values := values
                inExpression:IsPrepared := TRUE
            FINALLY
                subquery:TargetCursor := previousInTarget
                FOREACH VAR outerAlias IN addedOuterAliases
                    subquery:TableAliases:Remove(outerAlias)
                NEXT
                IF Used(alias)
                    (alias)->DbCloseArea()
                ENDIF
                IF savedArea > 0
                    DbSelectArea(savedArea)
                ENDIF
            END TRY
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR quantifiedExpression .AND. quantifiedExpression:IsQuantified()
            VAR quantifiedQuery := quantifiedExpression:Subquery
            LOCAL isQuantifiedCorrelated := HasExternalSubqueryReference(quantifiedQuery) AS LOGIC
            IF refreshCorrelated .AND. !isQuantifiedCorrelated .AND. quantifiedExpression:IsPrepared
                RETURN
            ENDIF
            IF isQuantifiedCorrelated
                IF outerTableAliases == NULL .OR. HasUnsupportedSubqueryCorrelation(quantifiedQuery, outerTableAliases)
                    THROW Error{"Only references to the immediate outer query in a quantified subquery WHERE clause are supported"}
                ENDIF
                IF deferCorrelated
                    quantifiedExpression:Values := List<USUAL>{}
                    quantifiedExpression:IsPrepared := TRUE
                    RETURN
                ENDIF
            ENDIF
            IF quantifiedQuery:SelectList:Count != 1
                THROW Error{"Quantified subquery must return exactly one column"}
            ENDIF
            LOCAL quantifiedAlias := "SQ" + Guid.NewGuid():ToString("N"):Substring(0, 8) AS STRING
            LOCAL previousQuantifiedTarget := quantifiedQuery:TargetCursor AS STRING
            quantifiedQuery:TargetCursor := quantifiedAlias
            VAR savedQuantifiedArea := VoDbGetSelect()
            LOCAL addedQuantifiedAliases := List<STRING>{} AS List<STRING>
            quantifiedExpression:IsPrepared := FALSE
            TRY
                IF isQuantifiedCorrelated
                    FOREACH VAR outerAlias IN outerTableAliases
                        IF !quantifiedQuery:TableAliases:ContainsKey(outerAlias:Key)
                            quantifiedQuery:TableAliases[outerAlias:Key] := outerAlias:Value
                            addedQuantifiedAliases:Add(outerAlias:Key)
                        ENDIF
                    NEXT
                ENDIF
                ExecuteSelect(quantifiedQuery)
                IF !Used(quantifiedAlias) .OR. (quantifiedAlias)->FCount() != 1
                    THROW Error{"Quantified subquery must return exactly one column"}
                ENDIF
                VAR quantifiedValues := List<USUAL>{}
                (quantifiedAlias)->DbGoTop()
                DO WHILE !(quantifiedAlias)->Eof()
                    quantifiedValues:Add((USUAL)(quantifiedAlias)->FieldGet(1))
                    (quantifiedAlias)->DbSkip(1)
                ENDDO
                quantifiedExpression:Values := quantifiedValues
                quantifiedExpression:IsPrepared := TRUE
            FINALLY
                quantifiedQuery:TargetCursor := previousQuantifiedTarget
                FOREACH VAR outerAlias IN addedQuantifiedAliases
                    quantifiedQuery:TableAliases:Remove(outerAlias)
                NEXT
                IF Used(quantifiedAlias)
                    (quantifiedAlias)->DbCloseArea()
                ENDIF
                IF savedQuantifiedArea > 0
                    DbSelectArea(savedQuantifiedArea)
                ENDIF
            END TRY
            RETURN
        ENDIF
        IF expression IS SqlParenExpressionContext VAR parenExpression
            PrepareSubqueryExpression(parenExpression:Expr, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            PrepareSubqueryExpression(prefixExpression:Expr, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            PrepareSubqueryExpression(binaryExpression:Left, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
            PrepareSubqueryExpression(binaryExpression:Right, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                PrepareSubqueryExpression(child, outerTableAliases, deferCorrelated, refreshCorrelated, scalarMemos)
            NEXT
        ENDIF
        RETURN

    PRIVATE STATIC METHOD TryCreateCorrelatedScalarMemo(subquery AS FoxSelectContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>) AS SqlCorrelatedScalarMemo
        IF subquery:SelectList:Count != 1 .OR. subquery:TableList:Count == 0 .OR. ;
           subquery:GroupByItems:Count != 0 .OR. ;
           subquery:HavingClause != NULL .OR. subquery:OrderByClause:Count != 0 .OR. ;
           subquery:UnionBranches:Count != 0 .OR. subquery:IsDistinct .OR. ;
           !String.IsNullOrEmpty(subquery:TopCount)
            RETURN NULL
        ENDIF

        VAR correlationKeys := List<SqlEqualityKeyFieldPair>{}
        VAR residualWhere := ExtractCorrelatedKeyEqualities(subquery:WhereClause, ;
            subquery:TableAliases, outerTableAliases, correlationKeys)
        IF correlationKeys:Count < 1 .OR. ;
           (residualWhere != NULL .AND. ;
            (HasExternalSubqueryDependency(residualWhere, subquery:TableAliases) .OR. ;
             ContainsInSubqueryExpression(residualWhere)))
            RETURN NULL
        ENDIF
        LOCAL outerValueCodeBlocks := List<CODEBLOCK>{} AS List<CODEBLOCK>
        FOREACH VAR keyPair IN correlationKeys
            VAR outerField := keyPair:OuterField
            LOCAL resolvedOuterTable := outerField:Table AS STRING
            outerTableAliases:TryGetValue(outerField:Table, OUT resolvedOuterTable)
            LOCAL resolvedInnerTable := keyPair:InnerField:Table AS STRING
            subquery:TableAliases:TryGetValue(keyPair:InnerField:Table, OUT resolvedInnerTable)
            IF !IsSqlEqualityKeyFieldType(HashJoinFieldType(resolvedOuterTable, outerField:Name)) .OR. ;
               !IsSqlEqualityKeyFieldType(HashJoinFieldType(resolvedInnerTable, keyPair:InnerField:Name))
                RETURN NULL
            ENDIF
            VAR outerValueCodeBlock := MCompile(outerField:ToResolvedString(outerTableAliases))
            IF outerValueCodeBlock == NULL
                RETURN NULL
            ENDIF
            outerValueCodeBlocks:Add(outerValueCodeBlock)
        NEXT
        RETURN SqlCorrelatedScalarMemo{outerValueCodeBlocks}

    PRIVATE STATIC METHOD HasCorrelatedInSubquery(expression AS SqlExpressionContext, ;
        tableAliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF HasExternalSubqueryReference(subqueryExpression:Subquery)
                IF HasUnsupportedSubqueryCorrelation(subqueryExpression:Subquery, tableAliases)
                    LOCAL subqueryKind := "subquery" AS STRING
                    IF subqueryExpression:IsScalar()
                        subqueryKind := "scalar subquery"
                    ELSEIF subqueryExpression:IsExists()
                        subqueryKind := "EXISTS subquery"
                    ELSEIF subqueryExpression:IsIn()
                        subqueryKind := "IN subquery"
                    ELSEIF subqueryExpression:IsQuantified()
                        subqueryKind := "quantified subquery"
                    ENDIF
                    THROW Error{"Only references to the immediate outer query in a " + subqueryKind + " WHERE clause are supported"}
                ENDIF
                RETURN TRUE
            ENDIF
            RETURN FALSE
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN HasCorrelatedInSubquery(parenExpression:Expr, tableAliases)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN HasCorrelatedInSubquery(prefixExpression:Expr, tableAliases)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN HasCorrelatedInSubquery(binaryExpression:Left, tableAliases) .OR. ;
                   HasCorrelatedInSubquery(binaryExpression:Right, tableAliases)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF HasCorrelatedInSubquery(child, tableAliases)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD HasUnsupportedSubqueryCorrelation(subquery AS FoxSelectContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>) AS LOGIC
        // This incremental implementation supports correlation only from the
        // subquery WHERE clause to aliases in its immediate parent SELECT.
        FOREACH VAR expression IN subquery:SelectList
            IF HasExternalSubqueryDependency(expression, subquery:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        IF HasExternalSubqueryDependency(subquery:HavingClause, subquery:TableAliases)
            RETURN TRUE
        ENDIF
        FOREACH VAR expression IN subquery:GroupByItems
            IF HasExternalSubqueryDependency(expression, subquery:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR join IN subquery:Joins
            IF HasExternalSubqueryDependency(join:OnClause, subquery:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN subquery:OrderByClause
            IF HasExternalSubqueryDependency(orderItem:Expression, subquery:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        IF subquery:UnionBranches:Count > 0
            RETURN TRUE
        ENDIF
        IF subquery:WhereClause == NULL
            RETURN TRUE
        ENDIF
        FOREACH VAR dependency IN subquery:WhereClause:GetTableDependencies(subquery:TableAliases)
            LOCAL isInnerTable := FALSE AS LOGIC
            FOREACH VAR innerTable IN subquery:TableAliases:Values
                IF innerTable:Equals(dependency, StringComparison.OrdinalIgnoreCase)
                    isInnerTable := TRUE
                    EXIT
                ENDIF
            NEXT
            IF isInnerTable
                LOOP
            ENDIF
            IF !outerTableAliases:ContainsKey(dependency)
                LOCAL isOuterTable := FALSE AS LOGIC
                FOREACH VAR outerTable IN outerTableAliases:Values
                    IF outerTable:Equals(dependency, StringComparison.OrdinalIgnoreCase)
                        isOuterTable := TRUE
                        EXIT
                    ENDIF
                NEXT
                IF !isOuterTable
                    RETURN TRUE
                ENDIF
            ENDIF
        NEXT
        RETURN FALSE

    // Validate lexical scopes before correlation aliases are temporarily added
    // to a subquery. Otherwise a grandparent can appear to be its parent.
    PRIVATE STATIC METHOD ContainsScalarSubquery(expression AS SqlExpressionContext) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. ;
           (subqueryExpression:IsScalar() .OR. subqueryExpression:IsQuantified())
            RETURN TRUE
        ELSEIF expression IS SqlParenExpressionContext VAR paren
            RETURN ContainsScalarSubquery(paren:Expr)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN ContainsScalarSubquery(prefix:Expr)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            RETURN ContainsScalarSubquery(binary:Left) .OR. ContainsScalarSubquery(binary:Right)
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR item IN composite:Exprs
                IF ContainsScalarSubquery(item)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    // The direct IN renderer produces a WHERE-safe Boolean, where UNKNOWN is
    // false. Applying NOT to that value would incorrectly turn UNKNOWN into
    // true, so wrapped membership predicates must use the three-value evaluator.
    PRIVATE STATIC METHOD ContainsNegatedMembership(expression AS SqlExpressionContext, ;
        negated := FALSE AS LOGIC) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ELSEIF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. subqueryExpression:IsIn()
            RETURN negated
        ELSEIF expression IS SqlInListExpressionContext
            RETURN negated
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN ContainsNegatedMembership(prefix:Expr, negated .OR. prefix:Op:Type == XTokenType.NOT)
        ELSEIF expression IS SqlParenExpressionContext VAR paren
            RETURN ContainsNegatedMembership(paren:Expr, negated)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            RETURN ContainsNegatedMembership(binary:Left, negated) .OR. ;
                   ContainsNegatedMembership(binary:Right, negated)
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR child IN composite:Exprs
                IF ContainsNegatedMembership(child, negated)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    // Only a positive conjunct can safely discard rows before the full WHERE.
    PRIVATE STATIC METHOD FindMembershipCandidate(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, tableName AS STRING) AS SqlSubqueryExpressionContext
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN FindMembershipCandidate(paren:Expr, aliases, tableName)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression .AND. ;
               logicExpression:Op:Type == XTokenType.AND
            VAR candidate := FindMembershipCandidate(logicExpression:Left, aliases, tableName)
            IF candidate != NULL
                RETURN candidate
            ENDIF
            RETURN FindMembershipCandidate(logicExpression:Right, aliases, tableName)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            IF inExpression:Values == NULL .OR. HasExternalSubqueryReference(inExpression:Subquery) .OR. ;
               !(inExpression:ValueExpression IS SqlNameExpressionContext VAR field) .OR. ;
               String.IsNullOrEmpty(field:Table)
                RETURN NULL
            ENDIF
            LOCAL resolved := field:Table AS STRING
            IF aliases:ContainsKey(field:Table)
                resolved := aliases[field:Table]
            ENDIF
            IF String.Equals(resolved, tableName, StringComparison.OrdinalIgnoreCase)
                RETURN inExpression
            ENDIF
        ENDIF
        RETURN NULL

    // Pruning must not suppress a scalar cardinality error or a failure opening
    // a correlated source. Only admit correlated shapes whose execution is
    // known to be single-row (COUNT) or existence-only and uses open fields.
    PRIVATE STATIC METHOD IsSafeCorrelatedCandidate(query AS FoxSelectContext, ;
        outerAliases AS Dictionary<STRING,STRING>, scalar AS LOGIC) AS LOGIC
        IF query:TableList:Count != 1 .OR. query:SelectList:Count != 1 .OR. ;
           query:Joins:Count != 0 .OR. query:GroupByItems:Count != 0 .OR. ;
           query:HavingClause != NULL .OR. query:UnionBranches:Count != 0 .OR. ;
           query:OrderByClause:Count != 0 .OR. query:IsDistinct .OR. ;
           !String.IsNullOrEmpty(query:TopCount)
            RETURN FALSE
        ENDIF
        LOCAL innerTable := (STRING)query:TableList[0] AS STRING
        IF !Used(innerTable)
            RETURN FALSE
        ENDIF
        IF scalar
            IF !(query:SelectList[0] IS SqlAggregateExpressionContext VAR aggregate) .OR. ;
               !aggregate:IsStar .OR. ;
               aggregate:FunctionToken:Type != XTokenType.COUNT .AND. ;
               aggregate:FunctionToken:Type != XTokenType.CNT
                RETURN FALSE
            ENDIF
        ELSE
            IF !(query:SelectList[0] IS SqlNameExpressionContext VAR selected) .OR. ;
               String.IsNullOrEmpty(selected:Table) .OR. !query:TableAliases:ContainsKey(selected:Table) .OR. ;
               !String.Equals(query:TableAliases[selected:Table], innerTable, StringComparison.OrdinalIgnoreCase) .OR. ;
               (innerTable)->FieldPos(selected:Name) == 0
                RETURN FALSE
            ENDIF
        ENDIF
        VAR correlationKeys := List<SqlEqualityKeyFieldPair>{}
        VAR innerOnlyWhere := ExtractCorrelatedKeyEqualities(query:WhereClause, ;
            query:TableAliases, outerAliases, correlationKeys)
        IF correlationKeys:Count == 0 .OR. ;
           (innerOnlyWhere != NULL .AND. ;
            (HasExternalSubqueryDependency(innerOnlyWhere, query:TableAliases) .OR. ;
             ContainsInSubqueryExpression(innerOnlyWhere)))
            RETURN FALSE
        ENDIF
        FOREACH VAR keyPair IN correlationKeys
            LOCAL innerKeyTable := keyPair:InnerField:Table AS STRING
            query:TableAliases:TryGetValue(keyPair:InnerField:Table, OUT innerKeyTable)
            LOCAL outerKeyTable := keyPair:OuterField:Table AS STRING
            outerAliases:TryGetValue(keyPair:OuterField:Table, OUT outerKeyTable)
            IF !String.Equals(innerKeyTable, innerTable, StringComparison.OrdinalIgnoreCase) .OR. ;
               !Used(outerKeyTable) .OR. ;
               !SqlEqualityKeyFieldsCompatible(outerKeyTable, keyPair:OuterField:Name, ;
                                                innerKeyTable, keyPair:InnerField:Name)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD HasUnsafeCorrelatedCandidate(expression AS SqlExpressionContext, ;
        outerAliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF subqueryExpression:IsQuantified()
                RETURN TRUE
            ELSEIF subqueryExpression:IsScalar()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery) .AND. ;
                       !IsSafeCorrelatedCandidate(subqueryExpression:Subquery, outerAliases, TRUE)
            ELSEIF subqueryExpression:IsExists()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery) .AND. ;
                       !IsSafeCorrelatedCandidate(subqueryExpression:Subquery, outerAliases, FALSE)
            ELSEIF subqueryExpression:IsIn()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery)
            ENDIF
        ELSEIF expression IS SqlParenExpressionContext VAR paren
            RETURN HasUnsafeCorrelatedCandidate(paren:Expr, outerAliases)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN HasUnsafeCorrelatedCandidate(prefix:Expr, outerAliases)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            RETURN HasUnsafeCorrelatedCandidate(binary:Left, outerAliases) .OR. ;
                   HasUnsafeCorrelatedCandidate(binary:Right, outerAliases)
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR item IN composite:Exprs
                IF HasUnsafeCorrelatedCandidate(item, outerAliases)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD IsSafeMembershipOperand(expression AS SqlExpressionContext, ;
        outerAliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            RETURN !HasExternalSubqueryReference(scalarExpression:Subquery) .OR. ;
                   IsSafeCorrelatedCandidate(scalarExpression:Subquery, outerAliases, TRUE)
        ELSEIF expression IS SqlNameExpressionContext VAR field
            IF String.IsNullOrEmpty(field:Table) .OR. !outerAliases:ContainsKey(field:Table)
                RETURN FALSE
            ENDIF
            VAR tableName := outerAliases[field:Table]
            RETURN Used(tableName) .AND. (tableName)->FieldPos(field:Name) > 0
        ELSEIF expression IS SqlLiteralExpressionContext VAR literal
            VAR tokenType := literal:Token:Type
            RETURN tokenType == XTokenType.NUMERIC_CONST .OR. tokenType == XTokenType.STRING_CONST .OR. ;
                   tokenType == XTokenType.DATE_CONST .OR. tokenType == XTokenType.DATETIME_CONST .OR. ;
                   tokenType == XTokenType.TRUE_CONST .OR. tokenType == XTokenType.FALSE_CONST
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD IsNumericMembershipOperand(expression AS SqlExpressionContext, ;
        outerAliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            // Deferred correlated values have not been read yet. Eligibility
            // already restricts them to COUNT(*), which is numeric.
            RETURN IsNil(scalarExpression:Value) .OR. scalarExpression:Value:IsNull .OR. scalarExpression:Value:IsNumeric
        ELSEIF expression IS SqlNameExpressionContext VAR field
            IF String.IsNullOrEmpty(field:Table) .OR. !outerAliases:ContainsKey(field:Table)
                RETURN FALSE
            ENDIF
            RETURN IsNumericSqlFieldType(HashJoinFieldType(outerAliases[field:Table], field:Name))
        ELSEIF expression IS SqlLiteralExpressionContext VAR literal
            RETURN literal:Token:Type == XTokenType.NUMERIC_CONST
        ENDIF
        RETURN FALSE

    // Do not skip evaluation of volatile expressions or expressions that can
    // fail on rows rejected by the bitmap.
    PRIVATE STATIC METHOD IsSafeMembershipRemainder(expression AS SqlExpressionContext, ;
        outerAliases AS Dictionary<STRING,STRING>, hasScalar AS LOGIC) AS LOGIC
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN IsSafeMembershipRemainder(paren:Expr, outerAliases, hasScalar)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression
            RETURN logicExpression:Op:Type == XTokenType.AND .AND. ;
                   IsSafeMembershipRemainder(logicExpression:Left, outerAliases, hasScalar) .AND. ;
                   IsSafeMembershipRemainder(logicExpression:Right, outerAliases, hasScalar)
        ELSEIF expression IS SqlCompareExpressionContext VAR comparison
            RETURN IsSafeMembershipOperand(comparison:Left, outerAliases) .AND. ;
                   IsSafeMembershipOperand(comparison:Right, outerAliases) .AND. ;
                   (!hasScalar .OR. (IsNumericMembershipOperand(comparison:Left, outerAliases) .AND. ;
                                     IsNumericMembershipOperand(comparison:Right, outerAliases)))
        ELSEIF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            RETURN inExpression:Values != NULL .AND. !HasExternalSubqueryReference(inExpression:Subquery) .AND. ;
                   IsSafeMembershipOperand(inExpression:ValueExpression, outerAliases)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR existsExpression .AND. existsExpression:IsExists()
            RETURN !HasExternalSubqueryReference(existsExpression:Subquery) .OR. ;
                   IsSafeCorrelatedCandidate(existsExpression:Subquery, outerAliases, FALSE)
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD BuildMembershipCandidates(expression AS SqlSubqueryExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, tableName AS STRING) AS List<LONG>
        LOCAL selectedArea := VoDbGetSelect() AS DWORD
        LOCAL savedRecNo := (LONG)(tableName)->RecNo() AS LONG
        LOCAL wasBof := (tableName)->Bof() AS LOGIC
        LOCAL wasEof := (tableName)->Eof() AS LOGIC
        LOCAL candidates := NULL AS List<LONG>
        TRY
            VAR predicate := MCompile(expression:ToResolvedString(aliases))
            IF predicate == NULL
                RETURN NULL
            ENDIF
            VAR bitmap := RecordBitmap{}
            bitmap:Length := (LONG)(tableName)->RecCount()
            VAR visited := List<LONG>{}
            (tableName)->DbGoTop()
            DO WHILE !(tableName)->Eof()
                LOCAL recordNumber := (LONG)(tableName)->RecNo() AS LONG
                VAR matchValue := (USUAL)predicate:Eval()
                visited:Add(recordNumber)
                IF !IsNil(matchValue) .AND. !matchValue:IsNull .AND. (LOGIC)matchValue
                    bitmap:SetMatchState(recordNumber, RecordBitmap.RecordMatchState.Match)
                ENDIF
                (tableName)->DbSkip(1)
            ENDDO
            candidates := List<LONG>{}
            FOREACH VAR recordNumber IN visited
                IF bitmap:GetMatchState(recordNumber) == RecordBitmap.RecordMatchState.Match
                    candidates:Add(recordNumber)
                ENDIF
            NEXT
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.MembershipBitmaps)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.MembershipCandidates, candidates:Count)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.MembershipScanned, visited:Count)
        CATCH AS Exception
            candidates := NULL
        FINALLY
            IF wasBof .AND. !wasEof
                (tableName)->DbGoTop()
                (tableName)->DbSkip(-1)
            ELSEIF wasEof
                (tableName)->DbGoBottom()
                (tableName)->DbSkip(1)
            ELSE
                DbGoto(savedRecNo, tableName)
            ENDIF
            IF selectedArea > 0
                DbSelectArea(selectedArea)
            ENDIF
        END TRY
        RETURN candidates

    PRIVATE STATIC METHOD BuildThreeValueOperand(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, groupContext := NULL AS FoxSelectContext, ;
        group := NULL AS SqlAggregateGroup, aggregates := NULL AS IList<SqlAggregateExpressionContext>, ;
        groupExpressions := NULL AS IList<SqlExpressionContext>) AS SqlThreeValuePredicate
        VAR operand := SqlThreeValuePredicate{}
        IF expression IS SqlSubqueryExpressionContext VAR scalar .AND. scalar:IsScalar()
            operand:Kind := "VALUE"
            operand:Subquery := scalar
        ELSEIF ContainsSqlNullSensitiveExpression(expression)
            RETURN BuildThreeValuePredicate(expression, aliases, groupContext, group, aggregates, groupExpressions)
        ELSE
            LOCAL source := expression:ToResolvedString(aliases) AS STRING
            IF groupContext != NULL .AND. group != NULL
                source := GroupExpressionValue(expression, groupContext, group, aggregates, groupExpressions)
            ENDIF
            operand:Kind := "VALUE"
            operand:ValueBlock := MCompile(source)
            IF operand:ValueBlock == NULL
                THROW Error{"Could not compile SQL expression operand: " + source}
            ENDIF
        ENDIF
        RETURN operand

    PRIVATE STATIC METHOD ContainsSqlNullSensitiveExpression(expression AS SqlExpressionContext) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlCompareExpressionContext .OR. expression IS SqlInListExpressionContext .OR. ;
           expression IS SqlLogicExpressionContext
            RETURN TRUE
        ELSEIF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            RETURN subqueryExpression:IsIn()
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            IF functionCall:FunctionToken != NULL .AND. functionCall:FunctionToken:Type == XTokenType.INLIST
                RETURN TRUE
            ENDIF
            FOREACH VAR argument IN functionCall:Exprs
                IF ContainsSqlNullSensitiveExpression(argument)
                    RETURN TRUE
                ENDIF
            NEXT
        ELSEIF expression IS SqlParenExpressionContext VAR parenthesized
            RETURN ContainsSqlNullSensitiveExpression(parenthesized:Expr)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN prefix:Op:Type == XTokenType.NOT .OR. ;
                   ContainsSqlNullSensitiveExpression(prefix:Expr)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            RETURN ContainsSqlNullSensitiveExpression(binary:Left) .OR. ;
                   ContainsSqlNullSensitiveExpression(binary:Right)
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR child IN composite:Exprs
                IF ContainsSqlNullSensitiveExpression(child)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    // Candidate pruning must not skip or duplicate calls whose behavior may be
    // observable. Opaque macro expressions and function calls therefore keep
    // the full scan/recheck path, even when another conjunct is indexable.
    PRIVATE STATIC METHOD ContainsPotentiallyVolatileExpression(expression AS SqlExpressionContext) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ELSEIF expression IS SqlSimpleExpressionContext .OR. expression IS SqlFunctionCallExpressionContext .OR. ;
               expression IS SqlSubqueryExpressionContext
            RETURN TRUE
        ELSEIF expression IS SqlParenExpressionContext VAR parenthesized
            RETURN ContainsPotentiallyVolatileExpression(parenthesized:Expr)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN ContainsPotentiallyVolatileExpression(prefix:Expr)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            RETURN ContainsPotentiallyVolatileExpression(binary:Left) .OR. ;
                   ContainsPotentiallyVolatileExpression(binary:Right)
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregate
            RETURN ContainsPotentiallyVolatileExpression(aggregate:Argument)
        ELSEIF expression IS SqlInListExpressionContext VAR inList
            IF ContainsPotentiallyVolatileExpression(inList:ValueExpression)
                RETURN TRUE
            ENDIF
            FOREACH VAR item IN inList:Items
                IF ContainsPotentiallyVolatileExpression(item)
                    RETURN TRUE
                ENDIF
            NEXT
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR child IN composite:Exprs
                IF ContainsPotentiallyVolatileExpression(child)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE
    END METHOD

    PRIVATE STATIC METHOD BuildThreeValuePredicate(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, groupContext := NULL AS FoxSelectContext, ;
        group := NULL AS SqlAggregateGroup, aggregates := NULL AS IList<SqlAggregateExpressionContext>, ;
        groupExpressions := NULL AS IList<SqlExpressionContext>) AS SqlThreeValuePredicate
        VAR node := SqlThreeValuePredicate{}
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN BuildThreeValuePredicate(paren:Expr, aliases, groupContext, group, aggregates, groupExpressions)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op:Type == XTokenType.NOT
            node:Kind := "NOT"
            node:Left := BuildThreeValuePredicate(prefix:Expr, aliases, groupContext, group, aggregates, groupExpressions)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression
            IF logicExpression:Op:Type == XTokenType.AND
                node:Kind := "AND"
            ELSEIF logicExpression:Op:Type == XTokenType.OR
                node:Kind := "OR"
            ELSE
                THROW Error{"Unsupported logical operator in scalar subquery predicate"}
            ENDIF
            node:Left := BuildThreeValuePredicate(logicExpression:Left, aliases, groupContext, group, aggregates, groupExpressions)
            node:Right := BuildThreeValuePredicate(logicExpression:Right, aliases, groupContext, group, aggregates, groupExpressions)
        ELSEIF expression IS SqlCompareExpressionContext VAR comparison
            node:Kind := "COMPARE"
            node:Op := comparison:Op:Type
            node:Left := BuildThreeValueOperand(comparison:Left, aliases, groupContext, group, aggregates, groupExpressions)
            node:Right := BuildThreeValueOperand(comparison:Right, aliases, groupContext, group, aggregates, groupExpressions)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR existsExpression .AND. existsExpression:IsExists()
            node:Kind := "EXISTS"
            node:Subquery := existsExpression
        ELSEIF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            node:Kind := "IN"
            node:Subquery := inExpression
            node:Negated := inExpression:IsNegated
            node:Left := BuildThreeValueOperand(inExpression:ValueExpression, aliases, groupContext, group, aggregates, groupExpressions)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR quantifiedExpression .AND. quantifiedExpression:IsQuantified()
            node:Kind := "QUANTIFIED"
            node:Subquery := quantifiedExpression
            node:Op := quantifiedExpression:Op:Type
            node:Left := BuildThreeValueOperand(quantifiedExpression:ValueExpression, aliases, groupContext, group, aggregates, groupExpressions)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            node:Kind := "BOOL"
            node:Subquery := scalarExpression
        ELSEIF expression IS SqlInListExpressionContext VAR inList
            node:Kind := "IN"
            node:Negated := inList:IsNegated
            node:Left := BuildThreeValueOperand(inList:ValueExpression, aliases, groupContext, group, aggregates, groupExpressions)
            node:Items := List<SqlThreeValuePredicate>{}
            FOREACH VAR item IN inList:Items
                node:Items:Add(BuildThreeValueOperand(item, aliases, groupContext, group, aggregates, groupExpressions))
            NEXT
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            IF functionCall:FunctionToken:Type == XTokenType.ISNULL
                node:Kind := "ISNULL"
                node:Left := BuildThreeValueOperand(functionCall:Exprs[0], aliases, groupContext, group, aggregates, groupExpressions)
            ELSEIF functionCall:FunctionToken:Type == XTokenType.INLIST
                node:Kind := "IN"
                node:Left := BuildThreeValueOperand(functionCall:Exprs[0], aliases, groupContext, group, aggregates, groupExpressions)
                node:Items := List<SqlThreeValuePredicate>{}
                FOR LOCAL itemIndex := 1 AS INT TO functionCall:Exprs:Count - 1
                    node:Items:Add(BuildThreeValueOperand(functionCall:Exprs[itemIndex], aliases, groupContext, group, aggregates, groupExpressions))
                NEXT
            ELSE
                node:Kind := "FUNCTION"
                node:FunctionToken := functionCall:FunctionToken
                node:Items := List<SqlThreeValuePredicate>{}
                FOREACH VAR argument IN functionCall:Exprs
                    node:Items:Add(BuildThreeValueOperand(argument, aliases, groupContext, group, aggregates, groupExpressions))
                NEXT
            ENDIF
        ELSEIF expression IS SqlBinaryExpressionContext VAR arithmeticExpression
            node:Kind := "ARITHMETIC"
            node:OperatorToken := arithmeticExpression:Op
            node:Left := BuildThreeValueOperand(arithmeticExpression:Left, aliases, groupContext, group, aggregates, groupExpressions)
            node:Right := BuildThreeValueOperand(arithmeticExpression:Right, aliases, groupContext, group, aggregates, groupExpressions)
        ELSEIF expression IS SqlPrefixExpressionContext VAR valuePrefix
            node:Kind := "PREFIX"
            node:OperatorToken := valuePrefix:Op
            node:Left := BuildThreeValueOperand(valuePrefix:Expr, aliases, groupContext, group, aggregates, groupExpressions)
        ELSEIF expression IS SqlNameExpressionContext .OR. expression IS SqlLiteralExpressionContext .OR. ;
               expression IS SqlSimpleExpressionContext
            node := BuildThreeValueOperand(expression, aliases, groupContext, group, aggregates, groupExpressions)
            node:Kind := "BOOL"
        ELSE
            THROW Error{"Unsupported predicate in WHERE containing a scalar subquery"}
        ENDIF
        RETURN node

    PRIVATE STATIC METHOD ValidateNestedSubqueries(expression AS SqlExpressionContext, ;
        parentAliases AS Dictionary<STRING,STRING>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        LOCAL child := NULL AS FoxSelectContext
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF subqueryExpression:IsIn() .OR. subqueryExpression:IsQuantified()
                ValidateNestedSubqueries(subqueryExpression:ValueExpression, parentAliases)
            ENDIF
            child := subqueryExpression:Subquery
        ELSEIF expression IS SqlParenExpressionContext VAR paren
            ValidateNestedSubqueries(paren:Expr, parentAliases)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            ValidateNestedSubqueries(prefix:Expr, parentAliases)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            ValidateNestedSubqueries(binary:Left, parentAliases)
            ValidateNestedSubqueries(binary:Right, parentAliases)
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR item IN composite:Exprs
                ValidateNestedSubqueries(item, parentAliases)
            NEXT
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            FOREACH VAR argument IN functionCall:Exprs
                ValidateNestedSubqueries(argument, parentAliases)
            NEXT
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregate
            ValidateNestedSubqueries(aggregate:Argument, parentAliases)
        ELSEIF expression IS SqlInListExpressionContext VAR inList
            ValidateNestedSubqueries(inList:ValueExpression, parentAliases)
            FOREACH VAR item IN inList:Items
                ValidateNestedSubqueries(item, parentAliases)
            NEXT
        ENDIF
        IF child != NULL
            IF HasExternalSubqueryReference(child) .AND. HasUnsupportedSubqueryCorrelation(child, parentAliases)
                THROW Error{"Only references to the immediate outer query in a subquery WHERE clause are supported"}
            ENDIF
            ValidateSelectSubqueries(child)
        ENDIF
        RETURN

    // Keep the parser syntax-focused. VFP rejects logical special-function
    // results when used with arithmetic operators; validate that semantic
    // mismatch here before row execution so empty sources behave consistently.
    PRIVATE STATIC METHOD ValidateSpecialFunctionArithmetic(query AS FoxSelectContext) AS VOID
        IF query == NULL
            RETURN
        ENDIF
        FOREACH VAR expression IN query:SelectList
            ValidateSpecialFunctionArithmeticExpression(expression)
        NEXT
        ValidateSpecialFunctionArithmeticExpression(query:WhereClause)
        ValidateSpecialFunctionArithmeticExpression(query:HavingClause)
        FOREACH VAR groupItem IN query:GroupByItems
            ValidateSpecialFunctionArithmeticExpression(groupItem)
        NEXT
        FOREACH VAR orderItem IN query:OrderByClause
            ValidateSpecialFunctionArithmeticExpression(orderItem:Expression)
        NEXT
        FOREACH VAR join IN query:Joins
            ValidateSpecialFunctionArithmeticExpression(join:OnClause)
        NEXT
        FOREACH VAR derivedTable IN query:DerivedTables
            ValidateSpecialFunctionArithmetic(derivedTable:Value)
        NEXT
        FOREACH VAR unionBranch IN query:UnionBranches
            ValidateSpecialFunctionArithmetic(unionBranch)
        NEXT
        RETURN

    PRIVATE STATIC METHOD ValidateSpecialFunctionArithmeticExpression(expression AS SqlExpressionContext) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlBinaryExpressionContext VAR binaryExpression
            IF IsArithmeticOperator(binaryExpression:Op:Type) .AND. ;
               (IsSpecialFunctionValue(binaryExpression:Left) .OR. ;
                IsSpecialFunctionValue(binaryExpression:Right))
                THROW Error{Gencode.EG_DATATYPE, "SQL", "Operator/operand type mismatch"}
            ENDIF
            ValidateSpecialFunctionArithmeticExpression(binaryExpression:Left)
            ValidateSpecialFunctionArithmeticExpression(binaryExpression:Right)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            IF (prefixExpression:Op:Type == XTokenType.PLUS .OR. ;
                prefixExpression:Op:Type == XTokenType.MINUS) .AND. ;
               IsSpecialFunctionValue(prefixExpression:Expr)
                THROW Error{Gencode.EG_DATATYPE, "SQL", "Operator/operand type mismatch"}
            ENDIF
            ValidateSpecialFunctionArithmeticExpression(prefixExpression:Expr)
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            ValidateSpecialFunctionArithmeticExpression(parenExpression:Expr)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            FOREACH VAR argument IN functionCall:Exprs
                ValidateSpecialFunctionArithmeticExpression(argument)
            NEXT
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            ValidateSpecialFunctionArithmeticExpression(aggregateExpression:Argument)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            ValidateSpecialFunctionArithmeticExpression(subqueryExpression:ValueExpression)
            ValidateSpecialFunctionArithmetic(subqueryExpression:Subquery)
        ELSEIF expression IS SqlInListExpressionContext VAR inListExpression
            ValidateSpecialFunctionArithmeticExpression(inListExpression:ValueExpression)
            FOREACH VAR item IN inListExpression:Items
                ValidateSpecialFunctionArithmeticExpression(item)
            NEXT
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                ValidateSpecialFunctionArithmeticExpression(child)
            NEXT
        ENDIF
        RETURN

    PRIVATE STATIC METHOD IsSpecialFunctionValue(expression AS SqlExpressionContext) AS LOGIC
        IF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN IsSpecialFunctionValue(parenExpression:Expr)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall .AND. ;
               functionCall:FunctionToken != NULL
            RETURN functionCall:FunctionToken:Type == XTokenType.ISNULL .OR. ;
                   functionCall:FunctionToken:Type == XTokenType.INLIST
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD IsArithmeticOperator(operatorType AS XTokenType) AS LOGIC
        RETURN operatorType == XTokenType.PLUS .OR. operatorType == XTokenType.MINUS .OR. ;
               operatorType == XTokenType.MULT .OR. operatorType == XTokenType.DIV .OR. ;
               operatorType == XTokenType.MOD .OR. operatorType == XTokenType.EXP

    PRIVATE STATIC METHOD ValidateSelectSubqueries(query AS FoxSelectContext) AS VOID
        ValidateSpecialFunctionArithmetic(query)
        FOREACH VAR derivedEntry IN query:DerivedTables
            IF HasExternalSubqueryReference(derivedEntry:Value)
                THROW Error{"Derived table subqueries cannot be correlated"}
            ENDIF
            ValidateSelectSubqueries(derivedEntry:Value)
        NEXT
        FOREACH VAR expression IN query:SelectList
            IF HasCorrelatedProjectionSubquery(expression) .AND. IsAggregateSelect(query)
                ValidateCorrelatedProjectionGrouping(expression, query)
            ENDIF
            ValidateNestedSubqueries(expression, query:TableAliases)
        NEXT
        ValidateNestedSubqueries(query:WhereClause, query:TableAliases)
        FOREACH VAR branch IN query:UnionBranches
            ValidateSelectSubqueries(branch)
        NEXT
        RETURN

    PRIVATE STATIC METHOD HasCorrelatedProjectionSubquery(expression AS SqlExpressionContext) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            RETURN HasExternalSubqueryReference(scalarExpression:Subquery)
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN HasCorrelatedProjectionSubquery(parenExpression:Expr)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN HasCorrelatedProjectionSubquery(prefixExpression:Expr)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN HasCorrelatedProjectionSubquery(binaryExpression:Left) .OR. ;
                   HasCorrelatedProjectionSubquery(binaryExpression:Right)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF HasCorrelatedProjectionSubquery(child)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD IsAggregateSelect(query AS FoxSelectContext) AS LOGIC
        IF query:GroupByItems:Count > 0
            RETURN TRUE
        ENDIF
        VAR aggregates := List<SqlAggregateExpressionContext>{}
        FOREACH VAR expression IN query:SelectList
            CollectAggregates(expression, aggregates)
        NEXT
        CollectAggregates(query:HavingClause, aggregates)
        FOREACH VAR orderItem IN query:OrderByClause
            CollectAggregates(orderItem:Expression, aggregates)
        NEXT
        RETURN aggregates:Count > 0

    PRIVATE STATIC METHOD ValidateCorrelatedProjectionGrouping(expression AS SqlExpressionContext, ;
            parentQuery AS FoxSelectContext) AS VOID
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            VAR subquery := scalarExpression:Subquery
            IF HasExternalSubqueryReference(subquery) .AND. ;
               HasUngroupedOuterReference(subquery:WhereClause, subquery:TableAliases, parentQuery)
                THROW Error{"Correlated scalar projection references must appear in GROUP BY"}
            ENDIF
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            ValidateCorrelatedProjectionGrouping(parenExpression:Expr, parentQuery)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            ValidateCorrelatedProjectionGrouping(prefixExpression:Expr, parentQuery)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            ValidateCorrelatedProjectionGrouping(binaryExpression:Left, parentQuery)
            ValidateCorrelatedProjectionGrouping(binaryExpression:Right, parentQuery)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                ValidateCorrelatedProjectionGrouping(child, parentQuery)
            NEXT
        ENDIF
        RETURN

    PRIVATE STATIC METHOD HasUngroupedOuterReference(expression AS SqlExpressionContext, ;
            innerAliases AS Dictionary<STRING,STRING>, parentQuery AS FoxSelectContext) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpression
            IF !String.IsNullOrEmpty(nameExpression:Table) .AND. ;
               !innerAliases:ContainsKey(nameExpression:Table) .AND. ;
               parentQuery:TableAliases:ContainsKey(nameExpression:Table)
                VAR resolvedReference := nameExpression:ToResolvedString(parentQuery:TableAliases)
                FOREACH VAR groupItem IN parentQuery:GroupByItems
                    VAR resolvedGroupExpression := ResolveGroupItem(groupItem, parentQuery)
                    VAR resolvedGroup := resolvedGroupExpression:ToResolvedString(parentQuery:TableAliases)
                    IF resolvedReference:Equals(resolvedGroup, StringComparison.OrdinalIgnoreCase)
                        RETURN FALSE
                    ENDIF
                NEXT
                RETURN TRUE
            ENDIF
            RETURN FALSE
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN HasUngroupedOuterReference(parenExpression:Expr, innerAliases, parentQuery)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN HasUngroupedOuterReference(prefixExpression:Expr, innerAliases, parentQuery)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN HasUngroupedOuterReference(binaryExpression:Left, innerAliases, parentQuery) .OR. ;
                   HasUngroupedOuterReference(binaryExpression:Right, innerAliases, parentQuery)
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN HasUngroupedOuterReference(aggregateExpression:Argument, innerAliases, parentQuery)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF HasUngroupedOuterReference(child, innerAliases, parentQuery)
                    RETURN TRUE
                ENDIF
            NEXT
        ELSEIF expression IS SqlInListExpressionContext VAR inListExpression
            IF HasUngroupedOuterReference(inListExpression:ValueExpression, innerAliases, parentQuery)
                RETURN TRUE
            ENDIF
            FOREACH VAR item IN inListExpression:Items
                IF HasUngroupedOuterReference(item, innerAliases, parentQuery)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD TryCreateCorrelatedInPlan(inExpression AS SqlSubqueryExpressionContext, ;
        outerTableAliases AS Dictionary<STRING,STRING>, outerTableName AS STRING) AS SqlCorrelatedInPlan
        VAR subquery := inExpression:Subquery
        IF !HasExternalSubqueryReference(subquery) .OR. ;
           HasUnsupportedSubqueryCorrelation(subquery, outerTableAliases) .OR. ;
           subquery:SelectList:Count != 1 .OR. subquery:TableList:Count != 1 .OR. ;
           subquery:Joins:Count != 0 .OR. subquery:GroupByItems:Count != 0 .OR. ;
           subquery:HavingClause != NULL .OR. subquery:OrderByClause:Count != 0 .OR. ;
           subquery:UnionBranches:Count != 0 .OR. subquery:IsDistinct .OR. ;
           !String.IsNullOrEmpty(subquery:TopCount)
            RETURN NULL
        ENDIF

        IF !(inExpression:ValueExpression IS SqlNameExpressionContext VAR outerValue) .OR. ;
           !(subquery:SelectList[0] IS SqlNameExpressionContext VAR innerValue) .OR. ;
           String.IsNullOrEmpty(outerValue:Table) .OR. String.IsNullOrEmpty(innerValue:Table)
            RETURN NULL
        ENDIF

        LOCAL resolvedOuterTable := outerValue:Table AS STRING
        outerTableAliases:TryGetValue(outerValue:Table, OUT resolvedOuterTable)
        IF !resolvedOuterTable:Equals(outerTableName, StringComparison.OrdinalIgnoreCase)
            RETURN NULL
        ENDIF
        LOCAL resolvedInnerTable := innerValue:Table AS STRING
        subquery:TableAliases:TryGetValue(innerValue:Table, OUT resolvedInnerTable)
        IF !resolvedInnerTable:Equals((STRING)subquery:TableList[0], StringComparison.OrdinalIgnoreCase)
            RETURN NULL
        ENDIF

        IF !SqlEqualityKeyFieldsCompatible(resolvedOuterTable, outerValue:Name, resolvedInnerTable, innerValue:Name)
            RETURN NULL
        ENDIF

        VAR correlationKeys := List<SqlEqualityKeyFieldPair>{}
        VAR innerOnlyWhere := ExtractCorrelatedKeyEqualities(subquery:WhereClause, ;
            subquery:TableAliases, outerTableAliases, correlationKeys)
        LOCAL hasMembershipCorrelation := FALSE AS LOGIC
        LOCAL outerKeyCodeBlocks := List<CODEBLOCK>{} AS List<CODEBLOCK>
        FOREACH VAR keyPair IN correlationKeys
            LOCAL pairOuterTable := keyPair:OuterField:Table AS STRING
            outerTableAliases:TryGetValue(keyPair:OuterField:Table, OUT pairOuterTable)
            LOCAL pairInnerTable := keyPair:InnerField:Table AS STRING
            subquery:TableAliases:TryGetValue(keyPair:InnerField:Table, OUT pairInnerTable)
            IF !SqlEqualityKeyFieldsCompatible(pairOuterTable, keyPair:OuterField:Name, ;
                                               pairInnerTable, keyPair:InnerField:Name)
                RETURN NULL
            ENDIF
            IF keyPair:OuterField:ToResolvedString(outerTableAliases):Equals( ;
               outerValue:ToResolvedString(outerTableAliases), StringComparison.OrdinalIgnoreCase) .AND. ;
               keyPair:InnerField:ToResolvedString(subquery:TableAliases):Equals( ;
               innerValue:ToResolvedString(subquery:TableAliases), StringComparison.OrdinalIgnoreCase)
                hasMembershipCorrelation := TRUE
            ENDIF
            VAR keyCodeBlock := MCompile(keyPair:OuterField:ToResolvedString(outerTableAliases))
            IF keyCodeBlock == NULL
                RETURN NULL
            ENDIF
            outerKeyCodeBlocks:Add(keyCodeBlock)
        NEXT
        IF correlationKeys:Count < 1 .OR. !hasMembershipCorrelation .OR. ;
           (innerOnlyWhere != NULL .AND. ;
            (HasExternalSubqueryDependency(innerOnlyWhere, subquery:TableAliases) .OR. ;
             ContainsInSubqueryExpression(innerOnlyWhere)))
            RETURN NULL
        ENDIF

        VAR outerValueCodeBlock := MCompile(outerValue:ToResolvedString(outerTableAliases))
        IF outerValueCodeBlock == NULL
            RETURN NULL
        ENDIF

        LOCAL innerAlias := "SQ" + Guid.NewGuid():ToString("N"):Substring(0, 8) AS STRING
        VAR innerSelect := CopySelectBranch(subquery, innerAlias)
        innerSelect:WhereClause := innerOnlyWhere
        VAR expandedSelectList := List<SqlExpressionContext>{}
        FOREACH VAR selectedExpression IN subquery:SelectList
            expandedSelectList:Add(selectedExpression)
        NEXT
        FOREACH VAR keyPair IN correlationKeys
            expandedSelectList:Add(keyPair:InnerField)
        NEXT
        innerSelect:SelectList := expandedSelectList
        LOCAL savedArea := VoDbGetSelect() AS DWORD
        VAR innerValueSet := Dictionary<USUAL[],BYTE>{SqlEqualityKeyComparer{}}
        VAR innerValues := Dictionary<USUAL[],Dictionary<USUAL[],BYTE>>{SqlEqualityKeyComparer{}}
        TRY
            ExecuteSelect(innerSelect)
            IF !Used(innerAlias)
                RETURN NULL
            ENDIF
            (innerAlias)->DbGoTop()
            DO WHILE !(innerAlias)->Eof()
                VAR value := (USUAL)(innerAlias)->FieldGet(1)
                VAR innerKey := USUAL[]{correlationKeys:Count}
                LOCAL hasNullKey := FALSE AS LOGIC
                FOR LOCAL keyIndex := 1 AS INT TO correlationKeys:Count
                    innerKey[keyIndex] := (USUAL)(innerAlias)->FieldGet(keyIndex + 1)
                    IF innerKey[keyIndex]:IsNull
                        hasNullKey := TRUE
                        EXIT
                    ENDIF
                NEXT
                IF !hasNullKey .AND. !value:IsNull
                    IF !innerValues:TryGetValue(innerKey, OUT innerValueSet)
                        innerValueSet := Dictionary<USUAL[],BYTE>{SqlEqualityKeyComparer{}}
                        innerValues[innerKey] := innerValueSet
                    ENDIF
                    VAR valueKey := USUAL[]{value}
                    IF !innerValueSet:ContainsKey(valueKey)
                        innerValueSet[valueKey] := 0
                    ENDIF
                ENDIF
                (innerAlias)->DbSkip(1)
            ENDDO
        FINALLY
            IF Used(innerAlias)
                (innerAlias)->DbCloseArea()
            ENDIF
            IF savedArea > 0
                DbSelectArea(savedArea)
            ENDIF
        END TRY
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelatedInPlans)
        RETURN SqlCorrelatedInPlan{outerValueCodeBlock, outerKeyCodeBlocks, innerValues, inExpression:IsNegated}

    PRIVATE STATIC METHOD ExtractCorrelatedKeyEqualities(expression AS SqlExpressionContext, ;
        innerAliases AS IDictionary<STRING,STRING>, outerAliases AS IDictionary<STRING,STRING>, ;
        keys AS IList<SqlEqualityKeyFieldPair>) AS SqlExpressionContext
        IF expression == NULL
            RETURN NULL
        ENDIF
        IF expression IS SqlParenExpressionContext VAR paren .AND. paren:Expr IS SqlCompareExpressionContext
            VAR residual := ExtractCorrelatedKeyEqualities(paren:Expr, innerAliases, outerAliases, keys)
            IF residual == NULL
                RETURN NULL
            ENDIF
            RETURN SqlParenExpressionContext{} { Open := paren:Open, Expr := residual, Close := paren:Close }
        ENDIF
        IF expression IS SqlLogicExpressionContext VAR logicExpression .AND. logicExpression:Op:Type == XTokenType.AND
            VAR leftResidual := ExtractCorrelatedKeyEqualities(logicExpression:Left, innerAliases, outerAliases, keys)
            VAR rightResidual := ExtractCorrelatedKeyEqualities(logicExpression:Right, innerAliases, outerAliases, keys)
            IF leftResidual == NULL
                RETURN rightResidual
            ELSEIF rightResidual == NULL
                RETURN leftResidual
            ENDIF
            RETURN SqlLogicExpressionContext{} { Left := leftResidual, Op := logicExpression:Op, Right := rightResidual }
        ENDIF
        IF expression IS SqlCompareExpressionContext VAR compare .AND. compare:Op:Type == XTokenType.EQ .AND. ;
           compare:Left IS SqlNameExpressionContext VAR leftField .AND. ;
           compare:Right IS SqlNameExpressionContext VAR rightField .AND. ;
           !String.IsNullOrEmpty(leftField:Table) .AND. !String.IsNullOrEmpty(rightField:Table)
            IF innerAliases:ContainsKey(leftField:Table) .AND. outerAliases:ContainsKey(rightField:Table)
                keys:Add(SqlEqualityKeyFieldPair{rightField, leftField})
                RETURN NULL
            ELSEIF innerAliases:ContainsKey(rightField:Table) .AND. outerAliases:ContainsKey(leftField:Table)
                keys:Add(SqlEqualityKeyFieldPair{leftField, rightField})
                RETURN NULL
            ENDIF
        ENDIF
        RETURN expression

    PRIVATE STATIC METHOD ContainsInSubqueryExpression(expression AS SqlExpressionContext) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext
            RETURN TRUE
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN ContainsInSubqueryExpression(parenExpression:Expr)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN ContainsInSubqueryExpression(prefixExpression:Expr)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN ContainsInSubqueryExpression(binaryExpression:Left) .OR. ;
                   ContainsInSubqueryExpression(binaryExpression:Right)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF ContainsInSubqueryExpression(child)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD HasExternalSubqueryReference(selectCtx AS FoxSelectContext) AS LOGIC
        FOREACH VAR expression IN selectCtx:SelectList
            IF HasExternalSubqueryDependency(expression, selectCtx:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        IF HasExternalSubqueryDependency(selectCtx:WhereClause, selectCtx:TableAliases) .OR. ;
           HasExternalSubqueryDependency(selectCtx:HavingClause, selectCtx:TableAliases)
            RETURN TRUE
        ENDIF
        FOREACH VAR expression IN selectCtx:GroupByItems
            IF HasExternalSubqueryDependency(expression, selectCtx:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR join IN selectCtx:Joins
            IF HasExternalSubqueryDependency(join:OnClause, selectCtx:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            IF HasExternalSubqueryDependency(orderItem:Expression, selectCtx:TableAliases)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR branch IN selectCtx:UnionBranches
            IF HasExternalSubqueryReference(branch)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD HasExternalSubqueryDependency(expression AS SqlExpressionContext, ;
            aliases AS Dictionary<STRING,STRING>) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR dependency IN expression:GetTableDependencies(aliases)
            LOCAL found := FALSE AS LOGIC
            FOREACH VAR tableName IN aliases:Values
                IF tableName:Equals(dependency, StringComparison.OrdinalIgnoreCase)
                    found := TRUE
                    EXIT
                ENDIF
            NEXT
            IF !found
                RETURN TRUE
            ENDIF
        NEXT
        IF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN HasExternalSubqueryDependency(parenExpression:Expr, aliases)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN HasExternalSubqueryDependency(prefixExpression:Expr, aliases)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN HasExternalSubqueryDependency(binaryExpression:Left, aliases) .OR. ;
                   HasExternalSubqueryDependency(binaryExpression:Right, aliases)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF HasExternalSubqueryDependency(child, aliases)
                    RETURN TRUE
                ENDIF
            NEXT
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN HasExternalSubqueryDependency(aggregateExpression:Argument, aliases)
        ELSEIF expression IS SqlInListExpressionContext VAR inListExpression
            IF HasExternalSubqueryDependency(inListExpression:ValueExpression, aliases)
                RETURN TRUE
            ENDIF
            FOREACH VAR item IN inListExpression:Items
                IF HasExternalSubqueryDependency(item, aliases)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    /// Determine whether a SELECT projection may produce NULL. LEFT JOIN's
    /// temporary source copies already mark NULL-extended fields nullable, so
    /// this uses the same metadata path for preserved and optional sides.
    PRIVATE STATIC METHOD IsSelectProjectionNullable(expression AS SqlExpressionContext, ;
        selectCtx AS FoxSelectContext) AS LOGIC
        IF expression == NULL
            RETURN TRUE
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpression
            RETURN IsSelectFieldNullable(nameExpression, selectCtx)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            RETURN TRUE
        ELSEIF expression IS SqlSubqueryExpressionContext VAR membershipNullableExpression .AND. membershipNullableExpression:IsIn()
            // IN can be unknown when the candidate or a subquery result is NULL.
            RETURN TRUE
        ELSEIF expression IS SqlInListExpressionContext VAR inListExpression
            IF IsSelectProjectionNullable(inListExpression:ValueExpression, selectCtx)
                RETURN TRUE
            ENDIF
            FOREACH VAR item IN inListExpression:Items
                IF IsSelectProjectionNullable(item, selectCtx)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN aggregateExpression:FunctionToken:Type != XTokenType.COUNT .AND. ;
                   aggregateExpression:FunctionToken:Type != XTokenType.CNT
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN IsSelectProjectionNullable(parenExpression:Expr, selectCtx)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN IsSelectProjectionNullable(prefixExpression:Expr, selectCtx)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN IsSelectProjectionNullable(binaryExpression:Left, selectCtx) .OR. ;
                   IsSelectProjectionNullable(binaryExpression:Right, selectCtx)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            IF functionCall:FunctionToken:Type == XTokenType.ISNULL
                RETURN FALSE
            ELSEIF functionCall:FunctionToken:Type == XTokenType.INLIST
                FOREACH VAR argument IN functionCall:Exprs
                    IF IsSelectProjectionNullable(argument, selectCtx)
                        RETURN TRUE
                    ENDIF
                NEXT
                RETURN FALSE
            ENDIF
            RETURN TRUE
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF IsSelectProjectionNullable(child, selectCtx)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE
        ELSEIF expression IS SqlLiteralExpressionContext VAR literalExpression
            RETURN literalExpression:Token:Type == XTokenType.NULL
        ELSEIF expression IS SqlSimpleExpressionContext
            // Opaque macro expressions have no parser-level nullability model.
            RETURN TRUE
        ENDIF
        // Subquery predicates and expression forms without established NULL
        // rules retain conservative nullable metadata.
        RETURN TRUE

    PRIVATE STATIC METHOD IsSelectFieldNullable(expression AS SqlNameExpressionContext, ;
        selectCtx AS FoxSelectContext) AS LOGIC
        LOCAL sourceTable := expression:Table AS STRING
        IF !String.IsNullOrEmpty(sourceTable)
            IF !selectCtx:TableAliases:TryGetValue(sourceTable, OUT VAR resolvedTable)
                resolvedTable := sourceTable
            ENDIF
            IF Used(resolvedTable)
                VAR fieldPos := (resolvedTable)->FieldPos(expression:Name)
                IF fieldPos > 0
                    VAR sourceStruct := (resolvedTable)->DbStruct()
                    RETURN (((LONG)sourceStruct[fieldPos][6] & (LONG)DBFFieldFlags.Nullable) != 0)
                ENDIF
            ENDIF
            RETURN TRUE
        ENDIF

        LOCAL foundField := FALSE AS LOGIC
        LOCAL nullable := TRUE AS LOGIC
        FOREACH VAR tableName IN selectCtx:TableList
            LOCAL currentTable := (STRING)tableName AS STRING
            IF Used(currentTable)
                VAR fieldPos := (currentTable)->FieldPos(expression:Name)
                IF fieldPos > 0
                    IF foundField
                        // Ambiguous names are rejected by normal resolution;
                        // stay conservative if metadata is requested first.
                        RETURN TRUE
                    ENDIF
                    VAR sourceStruct := (currentTable)->DbStruct()
                    nullable := ((LONG)sourceStruct[fieldPos][6] & (LONG)DBFFieldFlags.Nullable) != 0
                    foundField := TRUE
                ENDIF
            ENDIF
        NEXT
        RETURN IIF(foundField, nullable, TRUE)

    PRIVATE STATIC METHOD InferScalarProjectionFieldDefinition(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, ;
        derivedTables := NULL AS Dictionary<STRING,FoxSelectContext>) AS ARRAY
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            RETURN scalarExpression:ResultFieldDefinition
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN InferScalarProjectionFieldDefinition(parenExpression:Expr, aliases, derivedTables)
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpression
            LOCAL derivedQuery AS FoxSelectContext
            IF derivedTables != NULL .AND. !String.IsNullOrEmpty(nameExpression:Table) .AND. ;
               derivedTables:TryGetValue(nameExpression:Table, OUT derivedQuery)
                // During parent SELECT execution the materialized derived
                // source is open and carries the authoritative expanded schema.
                LOCAL derivedSource := nameExpression:Table AS STRING
                IF !aliases:TryGetValue(nameExpression:Table, OUT derivedSource)
                    derivedSource := nameExpression:Table
                ENDIF
                IF Used(derivedSource)
                    VAR derivedFieldPosition := (derivedSource)->FieldPos(nameExpression:Name)
                    IF derivedFieldPosition > 0
                        RETURN (derivedSource)->DbStruct()[derivedFieldPosition]
                    ENDIF
                ENDIF
                RETURN InferDerivedTableFieldDefinition(derivedQuery, nameExpression:Name)
            ENDIF
            LOCAL sourceTable := nameExpression:Table AS STRING
            IF String.IsNullOrEmpty(sourceTable)
                FOREACH VAR tableAlias IN aliases
                    VAR candidateTable := tableAlias:Value
                    VAR fieldPosition := (candidateTable)->FieldPos(nameExpression:Name)
                    IF fieldPosition > 0
                        sourceTable := candidateTable
                        EXIT
                    ENDIF
                NEXT
            ELSE
                aliases:TryGetValue(sourceTable, OUT sourceTable)
            ENDIF
            IF !String.IsNullOrEmpty(sourceTable) .AND. Used(sourceTable)
                VAR fieldPosition := (sourceTable)->FieldPos(nameExpression:Name)
                IF fieldPosition > 0
                    RETURN (sourceTable)->DbStruct()[fieldPosition]
                ENDIF
            ENDIF
            RETURN NULL
        ELSEIF expression IS SqlLiteralExpressionContext VAR literalExpression
            VAR token := literalExpression:Token
            SWITCH token:Type
            CASE XTokenType.NUMERIC_CONST
                VAR numberText := token:Text:Trim()
                VAR decimalPoint := numberText:IndexOf(".")
                LOCAL numericWidth := numberText:Length AS INT
                LOCAL numericDecimals := 0 AS INT
                IF decimalPoint >= 0
                    numericDecimals := numberText:Length - decimalPoint - 1
                    numericWidth--
                ENDIF
                RETURN {NULL, "N", Math.Max(1, numericWidth), numericDecimals, NULL, ;
                    (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.STRING_CONST
                VAR stringText := token:Text
                IF stringText:Length >= 2 .AND. ;
                   ((stringText:StartsWith("'") .AND. stringText:EndsWith("'")) .OR. ;
                    (stringText:StartsWith(Chr(34)) .AND. stringText:EndsWith(Chr(34))))
                    stringText := stringText:Substring(1, stringText:Length - 2)
                ENDIF
                stringText := stringText:Replace("''", "'"):Replace(Chr(34) + Chr(34), Chr(34))
                RETURN {NULL, "C", Math.Min(254, Math.Max(1, stringText:Length)), 0, NULL, ;
                    (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.TRUE_CONST
            CASE XTokenType.FALSE_CONST
                RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.DATE_CONST
                RETURN {NULL, "D", 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.DATETIME_CONST
                RETURN {NULL, "T", 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            OTHERWISE
                RETURN NULL
            END SWITCH
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            IF aggregateExpression:FunctionToken:Type == XTokenType.COUNT .OR. ;
               aggregateExpression:FunctionToken:Type == XTokenType.CNT
                RETURN {NULL, "N", 10, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ELSEIF aggregateExpression:FunctionToken:Type == XTokenType.MIN .OR. ;
                   aggregateExpression:FunctionToken:Type == XTokenType.MAX
                IF aggregateExpression:Argument IS SqlNameExpressionContext
                    RETURN InferScalarProjectionFieldDefinition(aggregateExpression:Argument, aliases, derivedTables)
                ENDIF
            ELSE
                RETURN {NULL, "N", 20, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            RETURN NULL
        ELSEIF expression IS SqlCompareExpressionContext .OR. expression IS SqlLogicExpressionContext
            RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ELSEIF expression IS SqlInListExpressionContext .OR. ;
               (expression IS SqlSubqueryExpressionContext VAR membershipSchemaExpression .AND. ;
                (membershipSchemaExpression:IsIn() .OR. membershipSchemaExpression:IsQuantified()))
            RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            IF prefixExpression:Op:Type == XTokenType.NOT
                RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            RETURN InferScalarProjectionFieldDefinition(prefixExpression:Expr, aliases, derivedTables)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            IF functionCall:FunctionToken:Type == XTokenType.ISNULL .OR. ;
               functionCall:FunctionToken:Type == XTokenType.INLIST
                // ExecuteSelectCore refines the nullable flag using the same
                // function rules and the active source schemas.
                RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            RETURN NULL
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN InferArithmeticFieldDefinition(binaryExpression, aliases, derivedTables)
        ELSEIF expression IS SqlCompositeExpressionContext
            // Chained comparison syntax is retained as a composite node.
            RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD InferArithmeticFieldDefinition(expression AS SqlBinaryExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, derivedTables AS Dictionary<STRING,FoxSelectContext>) AS ARRAY
        VAR leftDefinition := InferScalarProjectionFieldDefinition(expression:Left, aliases, derivedTables)
        VAR rightDefinition := InferScalarProjectionFieldDefinition(expression:Right, aliases, derivedTables)
        IF leftDefinition == NULL .OR. rightDefinition == NULL
            RETURN NULL
        ENDIF
        VAR leftType := ((STRING)leftDefinition[2]):ToUpperInvariant():Substring(0, 1)
        VAR rightType := ((STRING)rightDefinition[2]):ToUpperInvariant():Substring(0, 1)
        LOCAL leftNumeric := IsNumericSqlFieldType(leftType) AS LOGIC
        LOCAL rightNumeric := IsNumericSqlFieldType(rightType) AS LOGIC
        IF leftNumeric .AND. rightNumeric
            LOCAL leftWidth := (INT)leftDefinition[3] AS INT
            LOCAL rightWidth := (INT)rightDefinition[3] AS INT
            LOCAL leftDecimals := (INT)leftDefinition[4] AS INT
            LOCAL rightDecimals := (INT)rightDefinition[4] AS INT
            IF leftType == "I"
                leftWidth := 11
            ENDIF
            IF rightType == "I"
                rightWidth := 11
            ENDIF
            LOCAL numericWidth := Math.Max(leftWidth, rightWidth) AS INT
            LOCAL numericDecimals := Math.Max(leftDecimals, rightDecimals) AS INT
            IF (leftType != "N" .AND. leftType != "I") .OR. ;
               (rightType != "N" .AND. rightType != "I")
                RETURN {NULL, "N", 20, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            IF expression:Op:Type == XTokenType.PLUS .OR. expression:Op:Type == XTokenType.MINUS
                numericWidth++
            ENDIF
            numericWidth := Math.Min(20, Math.Max(numericDecimals + 1, numericWidth))
            RETURN {NULL, "N", numericWidth, numericDecimals, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF
        IF leftType == "C" .AND. rightType == "C" .AND. expression:Op:Type == XTokenType.PLUS
            VAR characterLength := (INT)leftDefinition[3] + (INT)rightDefinition[3]
            RETURN {NULL, "C", Math.Min(254, Math.Max(1, characterLength)), 0, NULL, ;
                (LONG)DBFFieldFlags.Nullable}
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD InferDerivedTableFieldDefinition(query AS FoxSelectContext, fieldName AS STRING) AS ARRAY
        IF query == NULL .OR. query:SelectList == NULL .OR. query:SelectList:Count == 0
            RETURN NULL
        ENDIF
        FOREACH VAR projection IN query:SelectList
            IF projection IS SqlWildcardExpressionContext
                // The actual derived cursor has the expanded schema. Without
                // that source context, a wildcard cannot be inferred here.
                RETURN NULL
            ENDIF
        NEXT
        LOCAL projectionAliases := List<STRING>{} AS List<STRING>
        FOR LOCAL i := 0 AS INT TO query:SelectList:Count - 1
            IF query:FieldSelectionList != NULL .AND. i < query:FieldSelectionList:Count .AND. ;
               !String.IsNullOrWhiteSpace(query:FieldSelectionList[i]:Alias)
                projectionAliases:Add(query:FieldSelectionList[i]:Alias)
            ELSE
                projectionAliases:Add(NULL)
            ENDIF
        NEXT
        VAR outputNames := ResolveSelectProjectionNames(query:SelectList, projectionAliases)
        FOR LOCAL i := 0 AS INT TO query:SelectList:Count - 1
            VAR outputName := outputNames[i]
            IF outputName:Equals(fieldName, StringComparison.OrdinalIgnoreCase)
                RETURN InferScalarProjectionFieldDefinition(query:SelectList[i], ;
                    query:TableAliases, query:DerivedTables)
            ENDIF
        NEXT
        RETURN NULL

    PRIVATE STATIC METHOD InferCorrelatedScalarResultFieldDefinition(query AS FoxSelectContext) AS ARRAY
        IF query:SelectList:Count != 1
            RETURN NULL
        ENDIF
        LOCAL previousArea := VoDbGetSelect() AS DWORD
        LOCAL openedTables := List<STRING>{} AS List<STRING>
        TRY
            IF !OpenScalarInferenceTables(query, openedTables)
                RETURN NULL
            ENDIF
            RETURN InferScalarProjectionFieldDefinition(query:SelectList[0], ;
                query:TableAliases, query:DerivedTables)
        FINALLY
            FOREACH VAR tableName IN openedTables
                IF Used(tableName)
                    (tableName)->DbCloseArea()
                ENDIF
            NEXT
            IF previousArea > 0
                DbSelectArea(previousArea)
            ENDIF
        END TRY

    PRIVATE STATIC METHOD OpenScalarInferenceTables(query AS FoxSelectContext, ;
        openedTables AS IList<STRING>) AS LOGIC
        IF query == NULL
            RETURN TRUE
        ENDIF
        FOREACH VAR tableName IN query:TableList
            LOCAL derivedQuery AS FoxSelectContext
            IF query:DerivedTables != NULL .AND. query:DerivedTables:TryGetValue(tableName, OUT derivedQuery)
                IF !OpenScalarInferenceTables(derivedQuery, openedTables)
                    RETURN FALSE
                ENDIF
            ELSEIF !Used(tableName)
                IF !FoxEmbeddedSQL.OpenArea(tableName)
                    RETURN FALSE
                ENDIF
                openedTables:Add(tableName)
            ENDIF
        NEXT
        RETURN TRUE

    STATIC METHOD ExecuteSelect(selectCtx AS FoxSelectContext) AS VOID
        LOCAL savedArea := VoDbGetSelect() AS DWORD
        LOCAL target := IIF(String.IsNullOrEmpty(selectCtx:TargetCursor), "QUERYRESULT", AllTrim(selectCtx:TargetCursor)) AS STRING
        LOCAL targetAlreadyOpen := Used(target) AS LOGIC
        LOCAL derivedExecutions := List<SqlDerivedTableExecution>{} AS List<SqlDerivedTableExecution>
        TRY
            ValidateSelectSubqueries(selectCtx)
            IF selectCtx:DerivedTables:Count > 0
                IF selectCtx:TableList:Count != selectCtx:Joins:Count + 1
                    THROW Error{"Derived tables require a valid ordered FROM source list"}
                ENDIF
                FOR LOCAL tableIndex := 0 AS INT TO selectCtx:TableList:Count - 1
                    VAR sourceAlias := (STRING)selectCtx:TableList[tableIndex]
                    IF selectCtx:DerivedTables:TryGetValue(sourceAlias, OUT VAR derivedQuery)
                        VAR execution := SqlDerivedTableExecution{}
                        execution:SourceIndex := tableIndex
                        execution:Alias := sourceAlias
                        execution:CursorName := "DT" + Guid.NewGuid():ToString("N"):Substring(0, 8)
                        execution:OriginalTableName := sourceAlias
                        execution:OriginalAliasTarget := selectCtx:TableAliases[sourceAlias]
                        IF tableIndex > 0
                            execution:OriginalJoinTableName := selectCtx:Joins[tableIndex - 1]:TableName
                        ENDIF
                        derivedExecutions:Add(execution)

                        VAR previousDerivedTarget := derivedQuery:TargetCursor
                        TRY
                            derivedQuery:TargetCursor := execution:CursorName
                            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.DerivedTableExecutions)
                            ExecuteSelect(derivedQuery)
                        FINALLY
                            derivedQuery:TargetCursor := previousDerivedTarget
                        END TRY
                        IF !Used(execution:CursorName)
                            THROW Error{"Derived table subquery did not produce a result cursor"}
                        ENDIF
                        selectCtx:TableList[tableIndex] := execution:CursorName
                        selectCtx:TableAliases[sourceAlias] := execution:CursorName
                        IF tableIndex > 0
                            selectCtx:Joins[tableIndex - 1]:TableName := execution:CursorName
                        ENDIF
                    ENDIF
                NEXT
                IF derivedExecutions:Count != selectCtx:DerivedTables:Count
                    THROW Error{"A derived table alias was not found in the FROM source list"}
                ENDIF
            ENDIF
            ValidateSelectSubqueries(selectCtx)
            ExecuteSelectCore(selectCtx)
        CATCH
            IF !targetAlreadyOpen .AND. Used(target)
                (target)->DbCloseArea()
            ENDIF
            IF savedArea > 0
                DbSelectArea(savedArea)
            ENDIF
            THROW
        FINALLY
            FOR LOCAL executionIndex := derivedExecutions:Count - 1 AS INT DOWNTO 0
                VAR execution := derivedExecutions[executionIndex]
                selectCtx:TableList[execution:SourceIndex] := execution:OriginalTableName
                selectCtx:TableAliases[execution:Alias] := execution:OriginalAliasTarget
                IF execution:SourceIndex > 0
                    selectCtx:Joins[execution:SourceIndex - 1]:TableName := execution:OriginalJoinTableName
                ENDIF
                IF Used(execution:CursorName)
                    (execution:CursorName)->DbCloseArea()
                ENDIF
            NEXT
        END TRY
        RETURN

    PRIVATE STATIC METHOD ExecuteSelectCore(selectCtx as FoxSelectContext) AS VOID
        // Implementation of SELECT execution
        // This will handle opening tables, selecting records, and returning results

        ValidateSelectSubqueries(selectCtx)

        IF selectCtx:UnionBranches != NULL .AND. selectCtx:UnionBranches:Count > 0
            ExecuteUnionSelect(selectCtx)
            RETURN
        ENDIF

        LOCAL hasLeftOuterJoin := FALSE AS LOGIC
        FOREACH VAR joinContext IN selectCtx:Joins
            IF joinContext:Kind == FoxSelectJoinKind.Left
                hasLeftOuterJoin := TRUE
                EXIT
            ENDIF
        NEXT

        IF hasLeftOuterJoin .AND. selectCtx:OuterJoinRows == NULL
            IF EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled()
                selectCtx:WorkAreaRecordSnapshot := CaptureWorkAreaRecordNumbers(selectCtx)
            ELSE
                selectCtx:WorkAreaRecordSnapshot := NULL
            ENDIF
            ExecuteLeftOuterJoinSelect(selectCtx)
            RETURN
        ENDIF

        // Validate that we have tables to query
        IF selectCtx:TableList:Count == 0
            THROW Error{"No tables specified in SELECT statement"}
        ENDIF

        // Remember whether the list contains a wildcard. Aggregate SELECTs
        // continue to reject wildcard projections below.
        LOCAL hasStarSelection AS LOGIC
        hasStarSelection := FALSE
        FOR LOCAL idx := 0 AS INT TO selectCtx:SelectList:Count - 1
            IF selectCtx:SelectList[idx] IS SqlWildcardExpressionContext
                hasStarSelection := TRUE
                EXIT
            ENDIF
        NEXT

        // Open all tables (for cross join implementation)
        LOCAL tableNames AS ARRAY
        LOCAL originalAreas AS ARRAY

        tableNames := {}
        originalAreas := {}

        FOR LOCAL i := 0 AS INT TO selectCtx:TableList:Count - 1
            LOCAL tableName AS STRING
            tableName := selectCtx:TableList[i]

            // Check if the table was already open before we opened it
            LOCAL wasAlreadyOpen AS LOGIC
            wasAlreadyOpen := DbSelectArea(tableName)  // This selects the area if it's open
            AAdd(originalAreas, wasAlreadyOpen)

            IF !wasAlreadyOpen
                // If not already open, open it
                IF ! FoxEmbeddedSQL.OpenArea(tableName)
                    THROW Error{"Could not open table: " + tableName}
                ENDIF
            ENDIF

            AAdd(tableNames, tableName)
        NEXT

        // Prepare uncorrelated projection subqueries once. Correlated values are
        // deferred until their current outer row or group is positioned.
        LOCAL scalarMemos := Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>{} ;
            AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>
        FOREACH VAR projectionExpression IN selectCtx:SelectList
            PrepareSubqueryExpression(projectionExpression, selectCtx:TableAliases, TRUE, FALSE, scalarMemos)
        NEXT

        LOCAL fieldList AS ARRAY
        LOCAL selectFieldNames AS ARRAY
        LOCAL selectExpressions AS ARRAY
        LOCAL projectionExpressions := List<SqlExpressionContext>{} AS List<SqlExpressionContext>
        LOCAL projectionAliases := List<STRING>{} AS List<STRING>
        LOCAL projectionFieldDefinitions := List<ARRAY>{} AS List<ARRAY>

        // Normalize wildcards into ordinary field projections, retaining their
        // position relative to named and computed items.
        IF selectCtx:SelectList:Count == 0
            THROW Error{"No columns specified in SELECT list"}
        ENDIF
        FOR LOCAL itemIndex := 0 AS INT TO selectCtx:SelectList:Count - 1
            VAR selection := selectCtx:SelectList[itemIndex]
            IF selection IS SqlWildcardExpressionContext VAR wildcard
                LOCAL firstSource := 1 AS DWORD
                LOCAL lastSource := ALen(tableNames) AS DWORD
                IF !String.IsNullOrWhiteSpace(wildcard:Table)
                    LOCAL wildcardSource := NULL AS STRING
                    IF !selectCtx:TableAliases:TryGetValue(wildcard:Table, OUT wildcardSource)
                        THROW Error{"Invalid alias specification: " + wildcard:Table}
                    ENDIF
                    LOCAL foundSource := FALSE AS LOGIC
                    FOR LOCAL sourceIndex := 1 AS DWORD TO ALen(tableNames)
                        IF ((STRING)tableNames[sourceIndex]):Equals(wildcardSource, StringComparison.OrdinalIgnoreCase)
                            firstSource := sourceIndex
                            lastSource := sourceIndex
                            foundSource := TRUE
                            EXIT
                        ENDIF
                    NEXT
                    IF !foundSource
                        THROW Error{"Invalid alias specification: " + wildcard:Table}
                    ENDIF
                ENDIF

                FOR LOCAL sourceIndex := firstSource AS DWORD TO lastSource
                    LOCAL currentTable := (STRING)tableNames[sourceIndex] AS STRING
                    VAR sourceStruct := (currentTable)->DbStruct()
                    FOR LOCAL fieldIndex := 1 AS DWORD TO ALen(sourceStruct)
                        LOCAL fieldInfo := sourceStruct[fieldIndex] AS ARRAY
                        LOCAL fieldName := (STRING)fieldInfo[1] AS STRING
                        LOCAL fieldExpression := SqlNameExpressionContext{} { ;
                            Table := currentTable, Name := fieldName, Tokens := List<XToken>{} } AS SqlNameExpressionContext
                        projectionExpressions:Add(fieldExpression)
                        projectionAliases:Add(NULL)
                        projectionFieldDefinitions:Add(fieldInfo)
                    NEXT
                NEXT
            ELSE
                projectionExpressions:Add(selection)
                LOCAL projectionAlias := NULL AS STRING
                IF selectCtx:FieldSelectionList != NULL .AND. itemIndex < selectCtx:FieldSelectionList:Count
                    projectionAlias := selectCtx:FieldSelectionList[itemIndex]:Alias
                ENDIF
                projectionAliases:Add(projectionAlias)
                projectionFieldDefinitions:Add(NULL)
            ENDIF
        NEXT

        LOCAL outputNames := ResolveSelectProjectionNames(projectionExpressions, projectionAliases) AS List<STRING>
        fieldList := {}
        selectFieldNames := {}
        selectExpressions := {}

        FOR LOCAL projectionIndex := 0 AS INT TO projectionExpressions:Count - 1
            VAR expr := projectionExpressions[projectionIndex]
            VAR exprStr := outputNames[projectionIndex]
            VAR resolvedExprStr := expr:ToResolvedString(selectCtx:TableAliases)
            LOCAL fieldInfo := projectionFieldDefinitions[projectionIndex] AS ARRAY
            LOCAL fieldFound := fieldInfo != NULL AS LOGIC

            // Resolve the source schema for named fields and infer metadata for
            // computed projections through the shared expression inference path.
            LOCAL exprTable := NULL AS STRING
            LOCAL exprField := NULL AS STRING
            IF expr IS SqlNameExpressionContext VAR nameCtx
                exprTable := nameCtx:Table
                exprField := nameCtx:Name
            ELSEIF expr IS SqlAggregateExpressionContext VAR schemaAggregate .AND. ;
                   (schemaAggregate:FunctionToken:Type == XTokenType.MIN .OR. ;
                    schemaAggregate:FunctionToken:Type == XTokenType.MAX) .AND. ;
                   schemaAggregate:Argument IS SqlNameExpressionContext VAR schemaName
                exprTable := schemaName:Table
                exprField := schemaName:Name
            ENDIF

            IF !fieldFound .AND. !String.IsNullOrEmpty(exprTable)
                LOCAL sourceTable := exprTable AS STRING
                IF !selectCtx:TableAliases:TryGetValue(exprTable, OUT sourceTable)
                    sourceTable := exprTable
                ENDIF
                IF Used(sourceTable)
                    VAR fieldPos := (sourceTable)->FieldPos(exprField)
                    IF fieldPos > 0
                        fieldFound := TRUE
                        fieldInfo := (sourceTable)->DbStruct()[fieldPos]
                    ENDIF
                ENDIF
            ELSEIF !fieldFound .AND. !String.IsNullOrEmpty(exprField)
                FOR LOCAL tableIdx := 1 AS DWORD TO ALen(tableNames)
                    LOCAL currentTable := (STRING)tableNames[tableIdx] AS STRING
                    VAR fieldPos := (currentTable)->FieldPos(exprField)
                    IF fieldPos > 0
                        fieldFound := TRUE
                        fieldInfo := (currentTable)->DbStruct()[fieldPos]
                        EXIT
                    ENDIF
                NEXT
            ENDIF

            IF !fieldFound .AND. ContainsScalarSubquery(expr)
                fieldInfo := InferScalarProjectionFieldDefinition(expr, selectCtx:TableAliases, ;
                    selectCtx:DerivedTables)
                IF fieldInfo == NULL
                    THROW Error{"Could not infer the result type of SELECT expression containing a scalar subquery: " + resolvedExprStr}
                ENDIF
                fieldFound := TRUE
            ELSEIF !fieldFound
                fieldInfo := InferScalarProjectionFieldDefinition(expr, selectCtx:TableAliases, ;
                    selectCtx:DerivedTables)
                fieldFound := fieldInfo != NULL
            ENDIF

            AAdd(selectFieldNames, exprStr)
            AAdd(selectExpressions, resolvedExprStr)

            LOCAL projectionNullable := IsSelectProjectionNullable(expr, selectCtx) AS LOGIC
            IF fieldFound .AND. fieldInfo != NULL
                LOCAL outputFlags := ((LONG)fieldInfo[6]) & _NOT((LONG)DBFFieldFlags.Nullable) AS LONG
                IF projectionNullable
                    outputFlags := outputFlags | (LONG)DBFFieldFlags.Nullable
                ENDIF
                AAdd(fieldList, {exprStr, fieldInfo[2], fieldInfo[3], fieldInfo[4], exprStr, outputFlags})
            ELSE
                LOCAL expressionAggregates := List<SqlAggregateExpressionContext>{} AS List<SqlAggregateExpressionContext>
                CollectAggregates(expr, expressionAggregates)
                IF expressionAggregates:Count > 0
                    LOCAL aggregateFunction := expressionAggregates[0]:FunctionToken:Type AS XTokenType
                    LOCAL outputFlags := IIF(projectionNullable, (LONG)DBFFieldFlags.Nullable, 0) AS LONG
                    IF aggregateFunction == XTokenType.COUNT .OR. aggregateFunction == XTokenType.CNT
                        AAdd(fieldList, {exprStr, "N", 10, 0, exprStr, outputFlags})
                    ELSE
                        AAdd(fieldList, {exprStr, "N", 20, 4, exprStr, outputFlags})
                    ENDIF
                ELSE
                    AAdd(fieldList, {exprStr, "C", 50, 0, exprStr, ;
                        IIF(projectionNullable, (LONG)DBFFieldFlags.Nullable, 0)})
                ENDIF
            ENDIF
        NEXT

        // Determine the result table name - use target cursor if specified
        VAR resultTable := "QUERYRESULT" // Default table name for SELECT results
        IF ! String.IsNullOrEmpty(AllTrim(selectCtx:TargetCursor))
            resultTable := AllTrim(selectCtx:TargetCursor)
        ENDIF

        // VFP replaces an INTO CURSOR target in its existing work area. Keep
        // that area number so the new result has the same observable identity.
        LOCAL existingResultArea := 0 AS DWORD
        IF Used(resultTable)
            existingResultArea := (DWORD)Select(resultTable)
            (resultTable)->DbCloseArea()
            DbSelectArea(existingResultArea)
        ENDIF

        // Create the result table
        LOCAL tempPath AS STRING
        tempPath := System.IO.Path.Combine(System.IO.Path.GetTempPath(), ;
            System.Guid.NewGuid():ToString("N") + ".dbf")

        TRY
        IF ! DbCreate(tempPath, fieldList, "DBFVFP", existingResultArea == 0, resultTable)
            THROW Error{"Could not create result table: " + resultTable}
        ENDIF

        // Resolve WHERE clause
        LOCAL whereClause AS STRING
        LOCAL whereCodeBlock := NULL AS CODEBLOCK
        LOCAL hasWhereClause AS LOGIC
        LOCAL hasCorrelatedWhere := FALSE AS LOGIC
        LOCAL threeValueWhere := NULL AS SqlThreeValuePredicate
        LOCAL correlatedInPlan AS SqlCorrelatedInPlan
        correlatedInPlan := NULL
        hasWhereClause := FALSE
        IF selectCtx:WhereClause != NULL
            IF SqlOptimizationsEnabled() .AND. tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0 .AND. ;
               selectCtx:WhereClause IS SqlSubqueryExpressionContext VAR correlatedInExpression .AND. ;
               correlatedInExpression:IsIn()
                correlatedInPlan := TryCreateCorrelatedInPlan( ;
                    correlatedInExpression, selectCtx:TableAliases, (STRING)tableNames[1])
            ENDIF
            IF correlatedInPlan == NULL
                hasCorrelatedWhere := HasCorrelatedInSubquery(selectCtx:WhereClause, selectCtx:TableAliases)
                PrepareSubqueryExpression(selectCtx:WhereClause, selectCtx:TableAliases, hasCorrelatedWhere)
                IF ContainsSqlNullSensitiveExpression(selectCtx:WhereClause) .OR. ;
                   ContainsScalarSubquery(selectCtx:WhereClause) .OR. ;
                   ContainsNegatedMembership(selectCtx:WhereClause)
                    threeValueWhere := BuildThreeValuePredicate(selectCtx:WhereClause, selectCtx:TableAliases)
                ELSE
                    whereClause := selectCtx:WhereClause:ToResolvedString(selectCtx:TableAliases)
                    whereCodeBlock := MCompile(whereClause)
                ENDIF
            ELSE
                // The semi-join plan evaluates the root predicate directly and
                // does not need a generated INLIST expression.
                whereClause := ""
            ENDIF
            hasWhereClause := TRUE
        ENDIF

        LOCAL joinCodeBlocks := List<SqlThreeValuePredicate>{} AS List<SqlThreeValuePredicate>
        FOREACH VAR joinContext IN selectCtx:Joins
            IF joinContext:Kind == FoxSelectJoinKind.Inner .OR. joinContext:Kind == FoxSelectJoinKind.Left
                PrepareSubqueryExpression(joinContext:OnClause, selectCtx:TableAliases)
                VAR joinCodeBlock := BuildThreeValueOperand(joinContext:OnClause, selectCtx:TableAliases)
                joinCodeBlocks:Add(joinCodeBlock)
            ENDIF
        NEXT

        // Build candidate pairs for the narrow two-table equijoin shape. The full ON
        // expression remains in joinCodeBlocks and is evaluated for every candidate.
        LOCAL useHashJoin := FALSE AS LOGIC
        LOCAL hashJoinCursor := NULL AS SqlHashJoinCursor
        IF SqlOptimizationsEnabled() .AND. tableNames:Count == 2 .AND. selectCtx:Joins:Count == 1 .AND. ;
           selectCtx:Joins[0]:Kind == FoxSelectJoinKind.Inner .AND. ;
           !ContainsPotentiallyVolatileExpression(selectCtx:Joins[0]:OnClause) .AND. ;
           !((STRING)tableNames[1]):Equals((STRING)tableNames[2], StringComparison.OrdinalIgnoreCase)
            VAR outerTable := (STRING)tableNames[1]
            VAR innerTable := (STRING)tableNames[2]
            VAR keyPairs := List<SqlEqualityKeyFieldPair>{}
            FindHashJoinKeys(selectCtx:Joins[0]:OnClause, selectCtx:TableAliases, outerTable, innerTable, keyPairs)
            IF keyPairs:Count > 0
                LOCAL outerKeyCodeBlocks := List<CODEBLOCK>{} AS List<CODEBLOCK>
                LOCAL innerKeyCodeBlocks := List<CODEBLOCK>{} AS List<CODEBLOCK>
                LOCAL compatible := TRUE AS LOGIC
                FOREACH VAR keyPair IN keyPairs
                    IF !SqlEqualityKeyFieldsCompatible(outerTable, keyPair:OuterField:Name, innerTable, keyPair:InnerField:Name)
                        compatible := FALSE
                        EXIT
                    ENDIF
                    VAR outerKeyCodeBlock := MCompile(keyPair:OuterField:ToResolvedString(selectCtx:TableAliases))
                    VAR innerKeyCodeBlock := MCompile(keyPair:InnerField:ToResolvedString(selectCtx:TableAliases))
                    IF outerKeyCodeBlock == NULL .OR. innerKeyCodeBlock == NULL
                        compatible := FALSE
                        EXIT
                    ENDIF
                    outerKeyCodeBlocks:Add(outerKeyCodeBlock)
                    innerKeyCodeBlocks:Add(innerKeyCodeBlock)
                NEXT
                IF compatible
                    VAR comparer := SqlEqualityKeyComparer{}
                    VAR keyBuckets := Dictionary<USUAL[],List<LONG>>{comparer}
                        TRY
                            (innerTable)->DbGoTop()
                            DO WHILE !(innerTable)->Eof()
                                VAR keyValue := USUAL[]{innerKeyCodeBlocks:Count}
                                LOCAL hasNullKey := FALSE AS LOGIC
                                FOR LOCAL keyIndex := 1 AS INT TO innerKeyCodeBlocks:Count
                                    keyValue[keyIndex] := (USUAL)innerKeyCodeBlocks[keyIndex-1]:Eval()
                                    IF keyValue[keyIndex]:IsNull
                                        hasNullKey := TRUE
                                        EXIT
                                    ENDIF
                                NEXT
                                IF !hasNullKey
                                    VAR innerRecNo := (LONG)(innerTable)->RecNo()
                                    IF keyBuckets:ContainsKey(keyValue)
                                        keyBuckets[keyValue]:Add(innerRecNo)
                                    ELSE
                                        VAR bucket := List<LONG>{}
                                        bucket:Add(innerRecNo)
                                        keyBuckets[keyValue] := bucket
                                    ENDIF
                                ENDIF
                                (innerTable)->DbSkip(1)
                            ENDDO

                            hashJoinCursor := SqlHashJoinCursor{outerTable, outerKeyCodeBlocks, keyBuckets}
                            useHashJoin := TRUE
                            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
                        CATCH AS Exception
                            hashJoinCursor := NULL
                            useHashJoin := FALSE
                        END TRY
                ENDIF
            ENDIF
        ENDIF

        // Try to optimize the WHERE clause using QueryOptimizer
        LOCAL optimizedBitmap := NULL AS RecordBitmap
        LOCAL useOptimization AS LOGIC
        LOCAL multiTableCandidates AS Dictionary<STRING,RecordBitmap>
        LOCAL multiTableCandidateRows AS Dictionary<STRING,List<LONG>>
        LOCAL useMembershipCandidates := FALSE AS LOGIC
        useOptimization := FALSE
        multiTableCandidates := NULL
        multiTableCandidateRows := NULL

        IF SqlOptimizationsEnabled() .AND. hasWhereClause .AND. correlatedInPlan == NULL .AND. ;
           !HasUnsafeCorrelatedCandidate(selectCtx:WhereClause, selectCtx:TableAliases) .AND. ;
           IsSafeMembershipRemainder(selectCtx:WhereClause, selectCtx:TableAliases, ContainsScalarSubquery(selectCtx:WhereClause)) .AND. ;
           tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0
            VAR membershipCandidate := FindMembershipCandidate(selectCtx:WhereClause, selectCtx:TableAliases, (STRING)tableNames[1])
            IF membershipCandidate != NULL
                VAR candidateRows := BuildMembershipCandidates(membershipCandidate, selectCtx:TableAliases, (STRING)tableNames[1])
                IF candidateRows != NULL
                    multiTableCandidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
                    multiTableCandidateRows[(STRING)tableNames[1]] := candidateRows
                    useMembershipCandidates := TRUE
                ENDIF
            ENDIF
        ENDIF

        IF SqlOptimizationsEnabled() .AND. hasWhereClause .AND. !hasCorrelatedWhere .AND. correlatedInPlan == NULL .AND. ;
           multiTableCandidateRows == NULL .AND. ;
           tableNames:Count == 1
            // Get the record count for optimization (only single table queries supported)
            LOCAL tableName AS STRING
            tableName := tableNames[1]
            VAR workarea := DbSelect()
            (tableName)->DbSelectArea()
            LOCAL recCount AS LONG
            recCount := (LONG)((tableName)->RecCount())
            (workarea)->DbSelectArea()

            // Try to optimize the WHERE clause
            optimizedBitmap := QueryOptimizer.OptimizeQuery(selectCtx:WhereClause, recCount, selectCtx:TableAliases)

            // Only use optimization if we got a valid bitmap and it's not all matches
            // (if all records match, we can skip optimization overhead)
            IF optimizedBitmap != NULL .AND. !optimizedBitmap:IsAllMatch()
                useOptimization := TRUE
            ENDIF
        ELSEIF SqlOptimizationsEnabled() .AND. hasWhereClause .AND. !hasCorrelatedWhere .AND. ;
               !ContainsPotentiallyVolatileExpression(selectCtx:WhereClause) .AND. tableNames:Count > 1 .AND. ;
               !useHashJoin .AND. !hasLeftOuterJoin
            // Build conservative per-table candidates for the nested-loop path.
            // The full WHERE and JOIN ON predicates are still evaluated below.
            LOCAL tableRecordCounts := Dictionary<STRING,LONG>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING,LONG>
            VAR workarea := DbSelect()
            FOR LOCAL tableIdx := 1 AS DWORD TO ALen(tableNames)
                VAR tableName := (STRING)tableNames[tableIdx]
                (tableName)->DbSelectArea()
                tableRecordCounts[tableName] := (LONG)(tableName)->RecCount()
            NEXT
            (workarea)->DbSelectArea()

            VAR candidatePlan := QueryOptimizer.OptimizeMultiTableQuery( ;
                selectCtx:WhereClause, selectCtx:TableAliases, tableRecordCounts)
            multiTableCandidates := candidatePlan:CandidateBitmaps

            // Materialize only selective candidates. Traversing with DbGoTop/DbSkip
            // preserves the table's current RDD order while capturing physical recnos.
            multiTableCandidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
            FOR LOCAL tableIdx := 1 AS DWORD TO ALen(tableNames)
                VAR candidateTable := (STRING)tableNames[tableIdx]
                LOCAL candidateBitmap AS RecordBitmap
                IF multiTableCandidates:TryGetValue(candidateTable, OUT candidateBitmap) .AND. ;
                   !candidateBitmap:IsAllMatch()
                    VAR candidateRecNos := List<LONG>{}
                    (tableNames[tableIdx])->DbGoTop()
                    DO WHILE !(tableNames[tableIdx])->Eof()
                        VAR candidateRecNo := (LONG)(tableNames[tableIdx])->RecNo()
                        IF candidateBitmap:GetMatchState(candidateRecNo) == RecordBitmap.RecordMatchState.Match
                            candidateRecNos:Add(candidateRecNo)
                        ENDIF
                        (tableNames[tableIdx])->DbSkip(1)
                    ENDDO
                    multiTableCandidateRows[candidateTable] := candidateRecNos
                ENDIF
            NEXT
        ENDIF

        // Check if DISTINCT is specified
        LOCAL isDistinct AS LOGIC
        isDistinct := selectCtx:IsDistinct

        // If TOP is specified, limit the number of records
        LOCAL maxRecords AS LONG
        maxRecords := -1 // -1 means no limit
        IF ! String.IsNullOrEmpty(selectCtx:TopCount)
            IF Int32.TryParse(selectCtx:TopCount, OUT maxRecords) .AND. maxRecords <= 0
                maxRecords := 1 // At least one record if TOP is specified
            ENDIF
        ENDIF

        LOCAL distinctValues := NULL AS HashSet<STRING>
        IF isDistinct
            distinctValues := HashSet<STRING>{}
        ENDIF

        LOCAL hasOrderBy := selectCtx:OrderByClause:Count > 0 AS LOGIC
        LOCAL aggregates := List<SqlAggregateExpressionContext>{} AS List<SqlAggregateExpressionContext>
        FOREACH VAR selectExpression IN selectCtx:SelectList
            CollectAggregates(selectExpression, aggregates)
        NEXT
        CollectAggregates(selectCtx:HavingClause, aggregates)
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            CollectAggregates(orderItem:Expression, aggregates)
        NEXT
        LOCAL aggregateMode := aggregates:Count > 0 .OR. selectCtx:GroupByItems:Count > 0 AS LOGIC
        LOCAL projectionEvaluators := List<SqlThreeValuePredicate>{} AS List<SqlThreeValuePredicate>
        FOR LOCAL projectionIndex := 0 AS INT TO projectionExpressions:Count - 1
            IF !aggregateMode .AND. ContainsSqlNullSensitiveExpression(projectionExpressions[projectionIndex])
                projectionEvaluators:Add(BuildThreeValuePredicate( ;
                    projectionExpressions[projectionIndex], selectCtx:TableAliases))
            ELSE
                projectionEvaluators:Add(NULL)
            ENDIF
        NEXT
        LOCAL groupExpressions := List<SqlExpressionContext>{} AS List<SqlExpressionContext>
        LOCAL groupCodeBlocks := List<SqlThreeValuePredicate>{} AS List<SqlThreeValuePredicate>
        LOCAL aggregateCodeBlocks := Dictionary<SqlAggregateExpressionContext,SqlThreeValuePredicate>{} AS Dictionary<SqlAggregateExpressionContext,SqlThreeValuePredicate>
        LOCAL havingCodeBlock := NULL AS SqlThreeValuePredicate
        LOCAL hasRowHaving := selectCtx:HavingClause != NULL .AND. !aggregateMode AS LOGIC
        IF aggregateMode
            IF hasStarSelection
                THROW Error{"SELECT * is not valid with GROUP BY or aggregate functions"}
            ENDIF
            FOREACH VAR groupItem IN selectCtx:GroupByItems
                VAR resolvedGroupItem := ResolveGroupItem(groupItem, selectCtx)
                VAR groupAggregates := List<SqlAggregateExpressionContext>{}
                CollectAggregates(resolvedGroupItem, groupAggregates)
                IF groupAggregates:Count > 0
                    THROW Error{"Aggregate functions are not allowed in GROUP BY"}
                ENDIF
                IF resolvedGroupItem IS SqlNameExpressionContext VAR groupField
                    LOCAL sourceTable := groupField:Table AS STRING
                    IF !String.IsNullOrEmpty(sourceTable)
                        selectCtx:TableAliases:TryGetValue(sourceTable, OUT sourceTable)
                    ELSE
                        FOREACH VAR tableAlias IN selectCtx:TableAliases
                            VAR candidateTable := tableAlias:Value
                            VAR fieldPosition := (candidateTable)->FieldPos(groupField:Name)
                            IF fieldPosition > 0
                                sourceTable := candidateTable
                                EXIT
                            ENDIF
                        NEXT
                    ENDIF
                    IF !String.IsNullOrEmpty(sourceTable)
                        VAR fieldPosition := (sourceTable)->FieldPos(groupField:Name)
                        IF fieldPosition > 0
                            VAR groupFieldType := ((STRING)(sourceTable)->DbStruct()[fieldPosition][2]):ToUpperInvariant()
                            IF groupFieldType == "M" .OR. groupFieldType == "G" .OR. groupFieldType == "W"
                                THROW Error{"Memo, General, and Blob fields cannot be used as GROUP BY keys"}
                            ENDIF
                        ENDIF
                    ENDIF
                ENDIF
                groupExpressions:Add(resolvedGroupItem)
                VAR groupCodeBlock := BuildThreeValueOperand(resolvedGroupItem, selectCtx:TableAliases)
                groupCodeBlocks:Add(groupCodeBlock)
            NEXT
            FOREACH VAR aggregate IN aggregates
                IF aggregate:FunctionToken:Type != XTokenType.COUNT .AND. aggregate:FunctionToken:Type != XTokenType.CNT .AND. ;
                   aggregate:FunctionToken:Type != XTokenType.SUM .AND. aggregate:FunctionToken:Type != XTokenType.AVG .AND. ;
                   aggregate:FunctionToken:Type != XTokenType.MIN .AND. aggregate:FunctionToken:Type != XTokenType.MAX
                    THROW Error{"Unsupported aggregate function: " + aggregate:FunctionToken:Text}
                ENDIF
                IF !aggregate:IsStar
                    VAR argumentCodeBlock := BuildThreeValueOperand(aggregate:Argument, selectCtx:TableAliases)
                    aggregateCodeBlocks[aggregate] := argumentCodeBlock
                ELSEIF aggregate:FunctionToken:Type != XTokenType.COUNT .AND. ;
                       aggregate:FunctionToken:Type != XTokenType.CNT
                    THROW Error{"Only COUNT(*) is supported with '*'"}
                ENDIF
            NEXT
        ENDIF
        IF hasRowHaving
            havingCodeBlock := BuildThreeValueOperand(selectCtx:HavingClause, selectCtx:TableAliases)
        ENDIF
        LOCAL orderCodeBlocks := List<SqlThreeValuePredicate>{} AS List<SqlThreeValuePredicate>
        LOCAL orderedRows := List<SqlSelectResultRow>{} AS List<SqlSelectResultRow>
        IF hasOrderBy .AND. !aggregateMode
            FOREACH VAR orderItem IN selectCtx:OrderByClause
                VAR orderCodeBlock := BuildThreeValueOperand(orderItem:Expression, selectCtx:TableAliases)
                orderCodeBlocks:Add(orderCodeBlock)
            NEXT
        ENDIF

        LOCAL recordCount AS DWORD
        recordCount := 0
        LOCAL aggregateGroups := Dictionary<STRING,SqlAggregateGroup>{} AS Dictionary<STRING,SqlAggregateGroup>
        LOCAL aggregateGroupList := List<SqlAggregateGroup>{} AS List<SqlAggregateGroup>
        IF aggregateMode .AND. groupExpressions:Count == 0
            VAR emptyGroup := SqlAggregateGroup{USUAL[]{0}, aggregates, 0}
            aggregateGroups[""] := emptyGroup
            aggregateGroupList:Add(emptyGroup)
        ENDIF

        // Position the precomputed LEFT JOIN tuples or initialize the regular traversal.
        LOCAL tablePositions AS ARRAY
        tablePositions := ArrayNew(ALen(tableNames))

        IF selectCtx:OuterJoinRows != NULL
            FOR LOCAL i := 1 AS DWORD TO ALen(tableNames)
                tablePositions[i] := 1
                IF selectCtx:OuterJoinRows:Count > 0
                    DbGoto(selectCtx:OuterJoinRows[0][i], tableNames[i])
                ENDIF
            NEXT
        ELSE
            FOR LOCAL i := 1 AS DWORD TO ALen(tableNames)
                tablePositions[i] := 1
                LOCAL candidateRecNos AS List<LONG>
                IF multiTableCandidateRows != NULL .AND. ;
                   multiTableCandidateRows:TryGetValue((STRING)tableNames[i], OUT candidateRecNos)
                    IF candidateRecNos:Count > 0
                        DbGoto(candidateRecNos[0], tableNames[i])
                    ELSEIF useMembershipCandidates
                        (tableNames[i])->DbGoTop()
                    ENDIF
                ELSE
                    (tableNames[i])->DbGoTop()
                ENDIF
            NEXT
        ENDIF

        // Main loop to iterate through all combinations
        LOCAL continueProcessing AS LOGIC
        LOCAL currentOuterRecNo AS LONG
        LOCAL currentInnerRecNo AS LONG
        IF selectCtx:OuterJoinRows != NULL
            continueProcessing := selectCtx:OuterJoinRows:Count > 0
        ELSE
            continueProcessing := TRUE
            FOR LOCAL tableIndex := 1 AS DWORD TO ALen(tableNames)
                LOCAL candidateRecNos AS List<LONG>
                IF multiTableCandidateRows != NULL .AND. ;
                   multiTableCandidateRows:TryGetValue((STRING)tableNames[tableIndex], OUT candidateRecNos)
                    IF candidateRecNos:Count == 0
                        continueProcessing := FALSE
                        EXIT
                    ENDIF
                ELSEIF (tableNames[tableIndex])->Eof()
                    continueProcessing := FALSE
                    EXIT
                ENDIF
            NEXT
        ENDIF
        IF continueProcessing .AND. useHashJoin
            continueProcessing := hashJoinCursor:MoveNext(OUT currentOuterRecNo, OUT currentInnerRecNo)
            IF continueProcessing
                DbGoto(currentOuterRecNo, tableNames[1])
                DbGoto(currentInnerRecNo, tableNames[2])
            ENDIF
        ENDIF

        // For optimization: track current record number for bitmap lookup
        // Only works for single-table queries; multi-table needs different approach
        LOCAL recNo AS LONG
        recNo := 0

        // Initialize first table to top if using optimization with single table
        IF useOptimization .AND. ALen(tableNames) == 1
            (tableNames[1])->DbGoTop()
            recNo := 1
        ENDIF

        DO WHILE continueProcessing
            // Check WHERE clause if present
            LOCAL includeRecord AS LOGIC
            includeRecord := TRUE

            // Evaluate join predicates before WHERE, matching SQL's row-combination semantics.
            IF includeRecord .AND. selectCtx:OuterJoinRows == NULL
                FOR LOCAL joinIndex := 0 AS INT TO joinCodeBlocks:Count - 1
                    IF !includeRecord
                        EXIT
                    ENDIF
                    TRY
                        includeRecord := joinCodeBlocks[joinIndex]:Evaluate() == 1
                    CATCH AS Exception
                        includeRecord := FALSE
                    END TRY
                NEXT
            ENDIF

            IF includeRecord .AND. hasWhereClause .AND. hasCorrelatedWhere .AND. correlatedInPlan == NULL
                // A correlated subquery depends on the current outer row. Rebuild its
                // value set and the WHERE codeblock for each row combination.
                PrepareSubqueryExpression(selectCtx:WhereClause, selectCtx:TableAliases, FALSE, TRUE)
                IF threeValueWhere == NULL
                    whereClause := selectCtx:WhereClause:ToResolvedString(selectCtx:TableAliases)
                    whereCodeBlock := MCompile(whereClause)
                    IF whereCodeBlock == NULL
                        THROW Error{"Could not compile correlated WHERE expression: " + whereClause}
                    ENDIF
                ENDIF
            ENDIF

            IF includeRecord .AND. hasWhereClause
                // Use optimized bitmap when available, otherwise evaluate codeblock
                IF correlatedInPlan != NULL
                    includeRecord := correlatedInPlan:Matches()
                ELSEIF threeValueWhere != NULL
                    IF useOptimization .AND. ALen(tableNames) == 1 .AND. recNo > 0
                        LOCAL currentRecNo := (LONG)(tableNames[1])->RecNo() AS LONG
                        includeRecord := optimizedBitmap:GetMatchState(currentRecNo) == RecordBitmap.RecordMatchState.Match .AND. ;
                            threeValueWhere:Evaluate() == 1
                    ELSE
                        includeRecord := threeValueWhere:Evaluate() == 1
                    ENDIF
                ELSEIF useOptimization .AND. ALen(tableNames) == 1 .AND. recNo > 0
                    // The bitmap is indexed by raw record numbers, but we're traversing in index order
                    // We need to seek to the physical record number from the bitmap
                    LOCAL currentRecNo := (LONG)(tableNames[1])->RecNo() as LONG
                    IF optimizedBitmap:GetMatchState(currentRecNo) == RecordBitmap.RecordMatchState.Match
                        includeRecord := TRUE
                    ELSE
                        includeRecord := FALSE
                    ENDIF
                ELSEIF hasWhereClause
                    TRY
                        includeRecord := whereCodeBlock:Eval()
                    CATCH AS Exception
                        includeRecord := FALSE
                    END TRY
                ENDIF
            ENDIF

            IF includeRecord .AND. hasRowHaving
                TRY
                    includeRecord := havingCodeBlock:Evaluate() == 1
                CATCH AS Exception
                    includeRecord := FALSE
                END TRY
            ENDIF

            // If the record matches the criteria, add it to the result
            IF includeRecord
                IF aggregateMode
                    LOCAL keyValues := USUAL[]{groupCodeBlocks:Count} AS USUAL[]
                    FOR LOCAL keyIndex := 1 AS INT TO groupCodeBlocks:Count
                        keyValues[keyIndex] := groupCodeBlocks[keyIndex-1]:Value()
                    NEXT
                    VAR key := GroupKey(keyValues)
                    LOCAL group AS SqlAggregateGroup
                    IF !aggregateGroups:TryGetValue(key, OUT group)
                        group := SqlAggregateGroup{keyValues, aggregates, (LONG)aggregateGroupList:Count}
                        aggregateGroups[key] := group
                        aggregateGroupList:Add(group)
                    ENDIF
                    IF group:InputCount == 0
                        group:SourceRecordNumbers := LONG[]{ALen(tableNames)}
                        FOR LOCAL sourceIndex := 1 AS INT TO ALen(tableNames)
                            group:SourceRecordNumbers[sourceIndex] := (LONG)(tableNames[sourceIndex])->RecNo()
                        NEXT
                    ENDIF
                    UpdateGroup(group, aggregates, aggregateCodeBlocks)
                ELSE
                // Get values from current record combination
                LOCAL sourceValues AS USUAL[]
                sourceValues := USUAL[]{ALen(selectFieldNames)}
                FOR LOCAL i := 1 AS DWORD TO ALen(selectFieldNames)
                    IF HasCorrelatedProjectionSubquery(projectionExpressions[(INT)i - 1])
                        PrepareSubqueryExpression(projectionExpressions[(INT)i - 1], ;
                            selectCtx:TableAliases, FALSE, TRUE, scalarMemos)
                        selectExpressions[i] := projectionExpressions[(INT)i - 1]:ToResolvedString(selectCtx:TableAliases)
                    ENDIF
                    LOCAL projectionEvaluator := projectionEvaluators[(INT)i - 1] AS SqlThreeValuePredicate
                    IF projectionEvaluator != NULL
                        sourceValues[i] := projectionEvaluator:Value()
                    ELSE
                        sourceValues[i] := &(selectExpressions[i])
                    ENDIF
                NEXT

                LOCAL recordAdded AS LOGIC
                recordAdded := FALSE

                IF isDistinct
                    // For DISTINCT, check if we've already seen this combination of values
                    VAR recordKey := ""
                    FOR LOCAL i := 1 AS DWORD TO ALen(selectFieldNames)
                        recordKey += sourceValues[i]:ToString() + "|"
                    NEXT

                    IF ! distinctValues:Contains(recordKey)
                        distinctValues:Add(recordKey)
                        recordAdded := TRUE
                    ENDIF
                ELSE
                    recordAdded := TRUE
                ENDIF

                IF recordAdded
                    IF hasOrderBy
                        LOCAL sortValues := USUAL[]{orderCodeBlocks:Count} AS USUAL[]
                        FOR LOCAL i := 1 AS DWORD TO orderCodeBlocks:Count
                            sortValues[i] := orderCodeBlocks[(INT)i-1]:Value()
                        NEXT
                        orderedRows:Add(SqlSelectResultRow{sourceValues, sortValues, (LONG)recordCount})
                    ELSE
                        AppendSelectResult(resultTable, fieldList, sourceValues)
                    ENDIF

                    recordCount++

                    // ORDER BY must be applied before TOP; collect all matching rows first.
                    IF !hasOrderBy .AND. maxRecords > 0 .AND. recordCount >= maxRecords
                        continueProcessing := FALSE
                    ENDIF
                ENDIF
                ENDIF // aggregateMode
            ENDIF

            // Only continue if we haven't reached the TOP limit
            IF continueProcessing
                // For single-table optimization, advance the table and check for EOF
                IF selectCtx:OuterJoinRows != NULL
                    LOCAL nextOuterRow := tablePositions[1] AS LONG
                    IF nextOuterRow < selectCtx:OuterJoinRows:Count
                        FOR LOCAL i := 1 AS DWORD TO ALen(tableNames)
                            DbGoto(selectCtx:OuterJoinRows[(INT)nextOuterRow][i], tableNames[i])
                            tablePositions[i] := nextOuterRow + 1
                        NEXT
                    ELSE
                        continueProcessing := FALSE
                    ENDIF
                ELSEIF useHashJoin
                    continueProcessing := hashJoinCursor:MoveNext(OUT currentOuterRecNo, OUT currentInnerRecNo)
                    IF continueProcessing
                        DbGoto(currentOuterRecNo, tableNames[1])
                        DbGoto(currentInnerRecNo, tableNames[2])
                    ELSE
                        (tableNames[1])->DbGoTop()
                        (tableNames[2])->DbGoTop()
                    ENDIF
                ELSEIF useOptimization .AND. ALen(tableNames) == 1
                    (tableNames[1])->DbSkip(1)
                    recNo++

                    // Check if we've reached the end of this table
                    IF (tableNames[1])->Eof()
                        continueProcessing := FALSE
                        (tableNames[1])->DbGoTop()  // Reset for cleanup
                    ENDIF
                ELSE
                    // Move to the next combination of records - implement proper nested loop logic
                    LOCAL positionIdx AS DWORD
                    positionIdx := ALen(tableNames)

                    // Handle carry-over when a table reaches EOF (like incrementing a multi-digit number)
                    DO WHILE positionIdx >= 1
                        LOCAL candidateRecNos AS List<LONG>
                        IF multiTableCandidateRows != NULL .AND. ;
                           multiTableCandidateRows:TryGetValue((STRING)tableNames[positionIdx], OUT candidateRecNos)
                            tablePositions[positionIdx]++
                            IF tablePositions[positionIdx] <= candidateRecNos:Count
                                DbGoto(candidateRecNos[(INT)tablePositions[positionIdx]-1], tableNames[positionIdx])
                            ELSE
                                (tableNames[positionIdx])->DbGoBottom()
                                (tableNames[positionIdx])->DbSkip(1)
                            ENDIF
                        ELSE
                            // Advance an unconstrained table with its normal RDD traversal.
                            (tableNames[positionIdx])->DbSkip(1)
                            tablePositions[positionIdx]++
                        ENDIF

                        // If this table hasn't reached EOF, we're done with carry-over
                        IF !(tableNames[positionIdx])->Eof()
                            EXIT  // Exit the carry-over loop
                        ENDIF

                        // If this table reached EOF, reset it and continue carry-over to next table
                        tablePositions[positionIdx] := 1
                        IF multiTableCandidateRows != NULL .AND. ;
                           multiTableCandidateRows:TryGetValue((STRING)tableNames[positionIdx], OUT candidateRecNos)
                            IF useMembershipCandidates .AND. ALen(tableNames) == 1
                                (tableNames[positionIdx])->DbGoTop()
                            ELSE
                                DbGoto(candidateRecNos[0], tableNames[positionIdx])
                            ENDIF
                        ELSE
                            (tableNames[positionIdx])->DbGoTop()
                        ENDIF

                        positionIdx--
                    ENDDO

                    // If we've gone past all tables (positionIdx > ALen(tableNames)),
                    // it means we've processed all combinations
                    IF positionIdx == 0
                        continueProcessing := FALSE
                    ENDIF
                ENDIF
            ENDIF
        ENDDO

        IF aggregateMode
            FOREACH VAR group IN aggregateGroupList
                IF selectCtx:HavingClause != NULL
                    VAR havingValue := EvaluateGroupedExpression(selectCtx:HavingClause, selectCtx, group, aggregates, groupExpressions)
                    IF havingValue:IsNull .OR. !(LOGIC)havingValue
                        LOOP
                    ENDIF
                ENDIF
                LOCAL resultValues := USUAL[]{selectCtx:SelectList:Count} AS USUAL[]
                FOR LOCAL selectIndex := 0 AS INT TO selectCtx:SelectList:Count - 1
                    IF HasCorrelatedProjectionSubquery(selectCtx:SelectList[selectIndex])
                        PositionAggregateGroupSources(selectCtx, group)
                        PrepareSubqueryExpression(selectCtx:SelectList[selectIndex], ;
                            selectCtx:TableAliases, FALSE, TRUE, scalarMemos)
                    ENDIF
                    resultValues[selectIndex+1] := EvaluateGroupedExpression( ;
                        selectCtx:SelectList[selectIndex], selectCtx, group, aggregates, groupExpressions)
                NEXT
                LOCAL recordAdded := TRUE AS LOGIC
                IF isDistinct
                    VAR distinctKey := GroupKey(resultValues)
                    recordAdded := !distinctValues:Contains(distinctKey)
                    IF recordAdded
                        distinctValues:Add(distinctKey)
                    ENDIF
                ENDIF
                IF recordAdded
                    IF hasOrderBy
                        LOCAL sortValues := USUAL[]{selectCtx:OrderByClause:Count} AS USUAL[]
                        FOR LOCAL orderIndex := 0 AS INT TO selectCtx:OrderByClause:Count - 1
                            sortValues[orderIndex+1] := EvaluateGroupedExpression( ;
                                selectCtx:OrderByClause[orderIndex]:Expression, selectCtx, group, aggregates, groupExpressions)
                        NEXT
                        orderedRows:Add(SqlSelectResultRow{resultValues, sortValues, group:Sequence})
                    ELSEIF maxRecords <= 0 .OR. recordCount < maxRecords
                        AppendSelectResult(resultTable, fieldList, resultValues)
                    ENDIF
                    recordCount++
                ENDIF
            NEXT
        ENDIF

        IF hasOrderBy
            orderedRows:Sort(SqlSelectResultRowComparer{selectCtx:OrderByClause})
            LOCAL rowsToWrite := orderedRows:Count AS LONG
            IF maxRecords > 0
                rowsToWrite := Math.Min(rowsToWrite, maxRecords)
            ENDIF
            FOR LOCAL rowIndex := 0 AS LONG UPTO rowsToWrite - 1
                AppendSelectResult(resultTable, fieldList, orderedRows[(INT)rowIndex]:Values)
            NEXT
        ENDIF

        // Close tables that weren't originally open
        FOR LOCAL i := 1 AS DWORD TO ALen(tableNames)
            IF !originalAreas[i]
                (tableNames[i])->DbCloseArea()
            ENDIF
        NEXT

        // Set the result table as the current work area
        DbSelectArea(resultTable)
        CATCH AS Exception
            // VFP closes an INTO CURSOR target when execution fails after
            // replacement has started. Also remove the partial result files.
            IF Used(resultTable)
                (resultTable)->DbCloseArea()
            ENDIF
            FOREACH VAR extension IN <STRING>{".DBF", ".FPT", ".CDX"}
                VAR resultFile := System.IO.Path.ChangeExtension(tempPath, extension)
                IF System.IO.File.Exists(resultFile)
                    System.IO.File.Delete(resultFile)
                ENDIF
            NEXT
            THROW
        END TRY

        RETURN

    PRIVATE STATIC METHOD ExecuteLeftOuterJoinSelect(source AS FoxSelectContext) AS VOID
        LOCAL temporaryAliases := List<STRING>{} AS List<STRING>
        LOCAL temporaryPaths := List<STRING>{} AS List<STRING>
        LOCAL execution AS FoxSelectContext
        TRY
            execution := CreateLeftJoinExecutionContext(source, OUT temporaryAliases, OUT temporaryPaths)
            execution:OuterJoinRows := BuildLeftJoinRows(execution)
            ExecuteSelect(execution)
        FINALLY
            FOREACH VAR temporaryAlias IN temporaryAliases
                IF Used(temporaryAlias)
                    (temporaryAlias)->DbCloseArea()
                ENDIF
            NEXT
            FOREACH VAR temporaryPath IN temporaryPaths
                IF System.IO.File.Exists(temporaryPath)
                    System.IO.File.Delete(temporaryPath)
                ENDIF
                VAR memoPath := System.IO.Path.ChangeExtension(temporaryPath, ".fpt")
                IF System.IO.File.Exists(memoPath)
                    System.IO.File.Delete(memoPath)
                ENDIF
            NEXT
        END TRY
        RETURN

    PRIVATE STATIC METHOD CreateLeftJoinExecutionContext(source AS FoxSelectContext, ;
                                                          temporaryAliases OUT List<STRING>, ;
                                                          temporaryPaths OUT List<STRING>) AS FoxSelectContext
        temporaryAliases := List<STRING>{}
        temporaryPaths := List<STRING>{}
        IF source:Joins:Count != source:TableList:Count - 1
            THROW Error{"LEFT JOIN requires an ordered FROM source list"}
        ENDIF

        VAR execution := CopySelectBranch(source, source:TargetCursor)
        execution:OuterJoinRows := NULL
        execution:WorkAreaRecordSnapshot := source:WorkAreaRecordSnapshot
        execution:TableList := List<STRING>{}
        execution:TableAliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR tableName IN source:TableList
            execution:TableList:Add(tableName)
        NEXT
        FOREACH VAR aliasEntry IN source:TableAliases
            execution:TableAliases[aliasEntry:Key] := aliasEntry:Value
        NEXT

        execution:Joins := List<FoxSelectJoinContext>{}
        FOR LOCAL joinIndex := 0 AS INT TO source:Joins:Count - 1
            VAR sourceJoin := source:Joins[joinIndex]
            VAR executionJoin := FoxSelectJoinContext{}
            executionJoin:TableName := sourceJoin:TableName
            executionJoin:Alias := sourceJoin:Alias
            executionJoin:Kind := sourceJoin:Kind
            executionJoin:OnClause := sourceJoin:OnClause
            executionJoin:NullRecordNumber := 0
            executionJoin:IsCommaSource := sourceJoin:IsCommaSource

            IF sourceJoin:Kind == FoxSelectJoinKind.Left
                LOCAL nullRecordNumber AS LONG
                LOCAL temporaryPath AS STRING
                VAR temporaryAlias := CreateNullableOuterJoinCopy(sourceJoin:TableName, OUT nullRecordNumber, OUT temporaryPath)
                temporaryAliases:Add(temporaryAlias)
                temporaryPaths:Add(temporaryPath)
                execution:TableList[joinIndex + 1] := temporaryAlias
                execution:TableAliases[sourceJoin:Alias] := temporaryAlias
                executionJoin:TableName := temporaryAlias
                executionJoin:NullRecordNumber := nullRecordNumber
            ENDIF
            execution:Joins:Add(executionJoin)
        NEXT
        RETURN execution

    PRIVATE STATIC METHOD CreateNullableOuterJoinCopy(sourceAlias AS STRING, nullRecordNumber OUT LONG, ;
                                                        temporaryPath OUT STRING) AS STRING
        LOCAL previousArea := DbSelect() AS DWORD
        LOCAL sourceWasOpen := DbSelectArea(sourceAlias) AS LOGIC
        IF !sourceWasOpen .AND. !FoxEmbeddedSQL.OpenArea(sourceAlias)
            THROW Error{"Could not open LEFT JOIN source table: " + sourceAlias}
        ENDIF

        VAR temporaryAlias := "FOXOUTER" + Guid.NewGuid():ToString("N"):Substring(0, 8):ToUpper()
        temporaryPath := System.IO.Path.Combine(System.IO.Path.GetTempPath(), ;
            "foxouter_" + Guid.NewGuid():ToString("N") + ".dbf")
        LOCAL temporaryCreated := FALSE AS LOGIC
        nullRecordNumber := 0
        TRY
            VAR sourceSchema := (sourceAlias)->DbStruct()
            LOCAL nullableSchema := ArrayNew(ALen(sourceSchema)) AS ARRAY
            FOR LOCAL fieldIndex := 1 AS INT TO ALen(sourceSchema)
                nullableSchema[fieldIndex] := AClone(sourceSchema[fieldIndex])
                nullableSchema[fieldIndex][6] := (LONG)nullableSchema[fieldIndex][6] | (LONG)DBFFieldFlags.Nullable
            NEXT
            IF !DbCreate(temporaryPath, nullableSchema, "DBFVFP", TRUE, temporaryAlias)
                THROW Error{"Could not create LEFT JOIN work table: " + temporaryAlias}
            ENDIF
            temporaryCreated := TRUE

            (sourceAlias)->DbGoTop()
            DO WHILE !(sourceAlias)->Eof()
                (temporaryAlias)->DbAppend()
                FOR LOCAL fieldIndex := 1 AS INT TO ALen(sourceSchema)
                    VAR sourceValue := (USUAL)(sourceAlias)->FieldGet(fieldIndex)
                    IF IsNull(sourceValue)
                        (temporaryAlias)->FieldPut(fieldIndex, NULL)
                    ELSE
                        (temporaryAlias)->FieldPut(fieldIndex, sourceValue)
                    ENDIF
                NEXT
                (sourceAlias)->DbSkip(1)
            ENDDO

            // An all-NULL record is the explicit row used for an unmatched LEFT JOIN.
            (temporaryAlias)->DbAppend()
            FOR LOCAL fieldIndex := 1 AS INT TO ALen(sourceSchema)
                (temporaryAlias)->FieldPut(fieldIndex, NULL)
            NEXT
            nullRecordNumber := (LONG)(temporaryAlias)->RecNo()
            RETURN temporaryAlias
        CATCH
            IF temporaryCreated .AND. Used(temporaryAlias)
                (temporaryAlias)->DbCloseArea()
            ENDIF
            THROW
        FINALLY
            IF !sourceWasOpen .AND. Used(sourceAlias)
                (sourceAlias)->DbCloseArea()
            ENDIF
            IF previousArea > 0
                DbSelectArea(previousArea)
            ENDIF
        END TRY

    PRIVATE STATIC METHOD BuildLeftJoinRows(selectCtx AS FoxSelectContext) AS List<LONG[]>
        LOCAL rows := List<LONG[]>{} AS List<LONG[]>
        IF selectCtx:TableList:Count == 0
            RETURN rows
        ENDIF

        LOCAL tableNames AS ARRAY
        tableNames := {}
        FOREACH VAR sourceTable IN selectCtx:TableList
            AAdd(tableNames, sourceTable)
        NEXT
        LOCAL joinCodeBlocks := List<SqlThreeValuePredicate>{} AS List<SqlThreeValuePredicate>
        FOR LOCAL joinIndex := 0 AS INT TO selectCtx:Joins:Count - 1
            VAR joinContext := selectCtx:Joins[joinIndex]
            IF joinContext:Kind != FoxSelectJoinKind.Cross
                PrepareSubqueryExpression(joinContext:OnClause, selectCtx:TableAliases)
                VAR joinCodeBlock := BuildThreeValueOperand(joinContext:OnClause, selectCtx:TableAliases)
                joinCodeBlocks:Add(joinCodeBlock)
            ELSE
                joinCodeBlocks:Add(NULL)
            ENDIF
        NEXT

        LOCAL firstTable := (STRING)tableNames[1] AS STRING
        (firstTable)->DbGoTop()
        DO WHILE !(firstTable)->Eof()
            LOCAL row := LONG[]{ALen(tableNames)} AS LONG[]
            row[1] := (LONG)(firstTable)->RecNo()
            AppendLeftJoinRows(selectCtx, tableNames, joinCodeBlocks, 2, row, rows)
            (firstTable)->DbGoto(row[1])
            (firstTable)->DbSkip(1)
        ENDDO
        RETURN rows

    PRIVATE STATIC METHOD AppendLeftJoinRows(selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
                                               joinCodeBlocks AS List<SqlThreeValuePredicate>, tableIndex AS INT, ;
                                               row AS LONG[], rows AS List<LONG[]>) AS VOID
        IF tableIndex > ALen(tableNames)
            LOCAL completedRow AS LONG[]
            completedRow := LONG[]{row:Length}
            FOR LOCAL i := 1 AS INT TO row:Length
                completedRow[i] := row[i]
            NEXT
            rows:Add(completedRow)
            RETURN
        ENDIF

        VAR joinContext := selectCtx:Joins[tableIndex - 2]
        VAR tableName := (STRING)tableNames[tableIndex]
        LOCAL foundMatch := FALSE AS LOGIC
        (tableName)->DbGoTop()
        DO WHILE !(tableName)->Eof()
            VAR candidateRecordNumber := (LONG)(tableName)->RecNo()
            IF joinContext:Kind == FoxSelectJoinKind.Left .AND. ;
               candidateRecordNumber == joinContext:NullRecordNumber
                (tableName)->DbSkip(1)
                LOOP
            ENDIF
            row[tableIndex] := candidateRecordNumber
            FOR LOCAL previousTable := 1 AS INT TO tableIndex - 1
                DbGoto(row[previousTable], tableNames[previousTable])
            NEXT

            LOCAL matches := joinContext:Kind == FoxSelectJoinKind.Cross AS LOGIC
            IF !matches
                TRY
                    RestoreOutOfScopeJoinSources(selectCtx, tableIndex - 2)
                    matches := joinCodeBlocks[tableIndex - 2]:Evaluate() == 1
                CATCH AS Exception
                    matches := FALSE
                END TRY
            ENDIF
            IF matches
                foundMatch := TRUE
                AppendLeftJoinRows(selectCtx, tableNames, joinCodeBlocks, tableIndex + 1, row, rows)
            ENDIF
            (tableName)->DbGoto(candidateRecordNumber)
            (tableName)->DbSkip(1)
        ENDDO

        IF !foundMatch .AND. joinContext:Kind == FoxSelectJoinKind.Left
            row[tableIndex] := joinContext:NullRecordNumber
            AppendLeftJoinRows(selectCtx, tableNames, joinCodeBlocks, tableIndex + 1, row, rows)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD CaptureWorkAreaRecordNumbers(selectCtx AS FoxSelectContext) AS Dictionary<STRING,LONG>
        VAR result := Dictionary<STRING,LONG>{StringComparer.OrdinalIgnoreCase}
        VAR previousArea := DbSelect()
        FOREACH VAR sourceName IN selectCtx:TableList
            IF Used(sourceName) .AND. !result:ContainsKey(sourceName)
                result[sourceName] := (LONG)(sourceName)->RecNo()
            ENDIF
        NEXT
        IF previousArea > 0
            DbSelectArea(previousArea)
        ENDIF
        RETURN result

    PRIVATE STATIC METHOD RestoreOutOfScopeJoinSources(selectCtx AS FoxSelectContext, joinIndex AS INT) AS VOID
        IF !EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled() .OR. ;
           selectCtx:WorkAreaRecordSnapshot == NULL .OR. joinIndex < 0 .OR. joinIndex >= selectCtx:Joins:Count
            RETURN
        ENDIF
        // A comma starts a new table expression. Earlier comma groups are outside
        // the operands of joins in the current group and VFP reads their current row.
        LOCAL scopeStart := 0 AS INT
        FOR LOCAL previousJoin := joinIndex - 1 AS INT DOWNTO 0
            IF selectCtx:Joins[previousJoin]:IsCommaSource
                scopeStart := previousJoin + 1
                EXIT
            ENDIF
        NEXT
        IF scopeStart == 0
            RETURN
        ENDIF
        VAR dependencies := selectCtx:Joins[joinIndex]:OnClause:GetTableDependencies(selectCtx:TableAliases)
        FOREACH VAR dependency IN dependencies
            LOCAL sourceIndex := -1 AS INT
            FOR LOCAL candidateIndex := 0 AS INT TO selectCtx:TableList:Count - 1
                IF String.Equals((STRING)selectCtx:TableList[candidateIndex], dependency, StringComparison.OrdinalIgnoreCase)
                    sourceIndex := candidateIndex
                    EXIT
                ENDIF
            NEXT
            IF sourceIndex >= 0 .AND. sourceIndex < scopeStart
                LOCAL recordNumber AS LONG
                IF selectCtx:WorkAreaRecordSnapshot:TryGetValue(dependency, OUT recordNumber) .AND. recordNumber > 0
                    DbGoto(recordNumber, dependency)
                ENDIF
            ENDIF
        NEXT
        RETURN

    PRIVATE STATIC METHOD ExecuteUnionSelect(selectCtx AS FoxSelectContext) AS VOID
        LOCAL branchContexts := List<FoxSelectContext>{} AS List<FoxSelectContext>
        branchContexts:Add(selectCtx)
        branchContexts:AddRange(selectCtx:UnionBranches)

        LOCAL branchAliases := List<STRING>{} AS List<STRING>
        LOCAL unionRows := NULL AS List<USUAL[]>
        LOCAL firstStruct := NULL AS ARRAY
        LOCAL resultAlias := "QUERYRESULT" AS STRING
        IF !String.IsNullOrEmpty(AllTrim(selectCtx:TargetCursor))
            resultAlias := AllTrim(selectCtx:TargetCursor)
        ENDIF

        TRY
            FOR LOCAL branchIndex := 0 AS INT TO branchContexts:Count - 1
                VAR branchAlias := "UNION" + (branchIndex + 1):ToString()
                WHILE Used(branchAlias) .OR. branchAliases:Contains(branchAlias)
                    branchAlias += "X"
                END WHILE
                branchAliases:Add(branchAlias)

                VAR branch := CopySelectBranch(branchContexts[branchIndex], branchAlias)
                ExecuteSelect(branch)

                IF branchIndex == 0
                    firstStruct := (branchAlias)->DbStruct()
                    unionRows := ReadUnionRows(branchAlias, firstStruct)
                ELSE
                    VAR branchStruct := (branchAlias)->DbStruct()
                    ValidateUnionSchema(firstStruct, branchStruct)
                    VAR branchRows := ReadUnionRows(branchAlias, branchStruct)
                    IF selectCtx:UnionAll[branchIndex - 1]
                        unionRows:AddRange(branchRows)
                    ELSE
                        VAR uniqueRows := List<USUAL[]>{}
                        FOREACH VAR row IN unionRows
                            AddUnionRowIfUnique(uniqueRows, row)
                        NEXT
                        FOREACH VAR row IN branchRows
                            AddUnionRowIfUnique(uniqueRows, row)
                        NEXT
                        unionRows := uniqueRows
                    ENDIF
                ENDIF
            NEXT

            IF firstStruct == NULL .OR. unionRows == NULL
                THROW Error{"UNION query did not produce a result schema"}
            ENDIF

            IF Used(resultAlias)
                (resultAlias)->DbCloseArea()
            ENDIF

            LOCAL tempPath := System.IO.Path.Combine(System.IO.Path.GetTempPath(), ;
                System.Guid.NewGuid():ToString("N") + ".dbf") AS STRING
            IF !DbCreate(tempPath, firstStruct, "DBFVFP", TRUE, resultAlias)
                THROW Error{"Could not create UNION result table: " + resultAlias}
            ENDIF

            IF selectCtx:OrderByClause:Count > 0
                VAR orderedRows := List<SqlSelectResultRow>{}
                FOR LOCAL rowIndex := 0 AS INT TO unionRows:Count - 1
                    LOCAL sortValues := USUAL[]{selectCtx:OrderByClause:Count} AS USUAL[]
                    FOR LOCAL orderIndex := 0 AS INT TO selectCtx:OrderByClause:Count - 1
                        VAR fieldIndex := ResolveUnionOrderField(selectCtx:OrderByClause[orderIndex]:Expression, firstStruct)
                        sortValues[orderIndex + 1] := unionRows[rowIndex][fieldIndex]
                    NEXT
                    orderedRows:Add(SqlSelectResultRow{unionRows[rowIndex], sortValues, rowIndex})
                NEXT
                orderedRows:Sort(SqlSelectResultRowComparer{selectCtx:OrderByClause})
                FOREACH VAR orderedRow IN orderedRows
                    AppendSelectResult(resultAlias, firstStruct, orderedRow:Values)
                NEXT
            ELSE
                FOREACH VAR row IN unionRows
                    AppendSelectResult(resultAlias, firstStruct, row)
                NEXT
            ENDIF

            DbSelectArea(resultAlias)
        FINALLY
            FOREACH VAR branchAlias IN branchAliases
                IF Used(branchAlias)
                    (branchAlias)->DbCloseArea()
                ENDIF
            NEXT
        END TRY
        RETURN

    PRIVATE STATIC METHOD CopySelectBranch(source AS FoxSelectContext, targetCursor AS STRING) AS FoxSelectContext
        LOCAL branch := FoxSelectContext{} AS FoxSelectContext
        branch:TopCount := source:TopCount
        branch:IsDistinct := source:IsDistinct
        branch:SelectList := source:SelectList
        branch:FieldSelectionList := source:FieldSelectionList
        branch:TableList := source:TableList
        branch:TableAliases := source:TableAliases
        branch:JoinList := source:JoinList
        branch:Joins := source:Joins
        branch:TargetCursor := targetCursor
        branch:WhereClause := source:WhereClause
        branch:GroupByClause := source:GroupByClause
        branch:GroupByItems := source:GroupByItems
        branch:HavingClause := source:HavingClause
        RETURN branch

    PRIVATE STATIC METHOD ReadUnionRows(alias AS STRING, schema AS ARRAY) AS List<USUAL[]>
        LOCAL rows := List<USUAL[]>{} AS List<USUAL[]>
        DbSelectArea(alias)
        DbGoTop()
        DO WHILE !Eof()
            LOCAL values := USUAL[]{ALen(schema)} AS USUAL[]
            FOR LOCAL fieldIndex := 1 AS INT TO ALen(schema)
                VAR fieldValue := FieldGet(fieldIndex)
                IF IsNull(fieldValue)
                    values[fieldIndex] := NULL
                ELSE
                    values[fieldIndex] := fieldValue
                ENDIF
            NEXT
            rows:Add(values)
            DbSkip(1)
        ENDDO
        RETURN rows

    PRIVATE STATIC METHOD ValidateUnionSchema(firstSchema AS ARRAY, nextSchema AS ARRAY) AS VOID
        IF ALen(firstSchema) != ALen(nextSchema)
            THROW Error{"UNION branches must return the same number of columns"}
        ENDIF
        FOR LOCAL fieldIndex := 1 AS INT TO ALen(firstSchema)
            LOCAL firstType := ((STRING)firstSchema[fieldIndex][2]):ToUpper() AS STRING
            LOCAL nextType := ((STRING)nextSchema[fieldIndex][2]):ToUpper() AS STRING
            IF firstType == nextType
                LOOP
            ENDIF
            LOCAL firstCode := firstType:Substring(0, 1) AS STRING
            LOCAL nextCode := nextType:Substring(0, 1) AS STRING
            LOCAL firstNumeric := "NIYFB":Contains(firstCode) AS LOGIC
            LOCAL nextNumeric := "NIYFB":Contains(nextCode) AS LOGIC
            LOCAL firstCharacter := firstCode == "C" .OR. firstCode == "V" AS LOGIC
            LOCAL nextCharacter := nextCode == "C" .OR. nextCode == "V" AS LOGIC
            IF !(firstNumeric .AND. nextNumeric) .AND. !(firstCharacter .AND. nextCharacter)
                THROW Error{"UNION column " + fieldIndex:ToString() + " has incompatible types " + firstType + " and " + nextType}
            ENDIF
        NEXT
        RETURN

    PRIVATE STATIC METHOD AddUnionRowIfUnique(rows AS List<USUAL[]>, candidate AS USUAL[]) AS VOID
        FOREACH VAR existing IN rows
            IF UnionRowsEqual(existing, candidate)
                RETURN
            ENDIF
        NEXT
        rows:Add(candidate)
        RETURN

    PRIVATE STATIC METHOD UnionRowsEqual(left AS USUAL[], right AS USUAL[]) AS LOGIC
        IF left:Length != right:Length
            RETURN FALSE
        ENDIF
        FOR LOCAL fieldIndex := 1 AS INT TO left:Length
            IF left[fieldIndex]:IsNull .OR. right[fieldIndex]:IsNull
                IF left[fieldIndex]:IsNull != right[fieldIndex]:IsNull
                    RETURN FALSE
                ENDIF
            ELSEIF left[fieldIndex]:CompareTo(right[fieldIndex]) != 0
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD ResolveUnionOrderField(expression AS SqlExpressionContext, schema AS ARRAY) AS INT
        LOCAL requestedName := AllTrim(expression:ToString()) AS STRING
        LOCAL ordinal AS INT
        IF Int32.TryParse(requestedName, OUT ordinal)
            IF ordinal >= 1 .AND. ordinal <= ALen(schema)
                RETURN ordinal
            ENDIF
            THROW Error{"UNION ORDER BY ordinal is outside the result column range"}
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpression
            requestedName := nameExpression:Name
        ENDIF
        FOR LOCAL fieldIndex := 1 AS INT TO ALen(schema)
            IF String.Equals((STRING)schema[fieldIndex][1], requestedName, StringComparison.OrdinalIgnoreCase)
                RETURN fieldIndex
            ENDIF
        NEXT
        THROW Error{"UNION ORDER BY must refer to a result column or ordinal: " + requestedName}

    STATIC METHOD AppendSelectResult(resultTable AS STRING, fieldList AS ARRAY, sourceValues AS USUAL[]) AS VOID
        (resultTable)->DbAppend()
        FOR LOCAL i := 1 AS DWORD TO sourceValues:Length
            // Explicitly set the null bit; append defaults vary by field type and RDD.
            IF sourceValues[i]:IsNull
                (resultTable)->FieldPut(i, NULL)
            ELSEIF fieldList[i][2] == "C"
                (resultTable)->FieldPut(i, sourceValues[i]:ToString())
            ELSEIF fieldList[i][2] == "N" .AND. UsualType(sourceValues[i]) == __UsualType.String .AND. ;
                   Double.TryParse(sourceValues[i]:ToString():Trim(), OUT VAR numericValue)
                (resultTable)->FieldPut(i, numericValue)
            ELSE
                (resultTable)->FieldPut(i, sourceValues[i])
            ENDIF
        NEXT
        RETURN

    STATIC METHOD CopySelectCursorToArray(cursorName AS STRING, arrayName AS STRING) AS VOID
        DbSelectArea(cursorName)

        LOCAL rowCount := (LONG)RecCount() AS LONG
        LOCAL columnCount := (LONG)FCount() AS LONG
        LOCAL currentValue := NULL AS USUAL
        LOCAL targetExists := XSharp.MemVar.TryGet(arrayName, OUT currentValue) AS LOGIC

        IF targetExists .AND. !IsArray(currentValue)
            THROW Error{__VfpStr(VFPErrors.VFP_VARIABLE_NOT_ARRAY, arrayName)}
        ENDIF

        // VFP leaves both undefined targets and existing arrays untouched when
        // the SELECT produces no rows.
        IF rowCount <= 0
            RETURN
        ENDIF

        LOCAL targetArray AS __FoxArray
        IF targetExists
            targetArray := __FoxRedim(currentValue, (DWORD)rowCount, (DWORD)columnCount)
        ELSE
            targetArray := __FoxArray{(DWORD)rowCount, (DWORD)columnCount}
        ENDIF

        DbGoTop()
        FOR LOCAL rowIndex := 1 AS LONG TO rowCount
            FOR LOCAL columnIndex := 1 AS LONG TO columnCount
                targetArray[rowIndex, columnIndex] := FieldGet((DWORD)columnIndex)
            NEXT
            IF rowIndex < rowCount
                DbSkip(1)
            ENDIF
        NEXT

        XSharp.MemVar.Put(arrayName, targetArray)
        RETURN

    STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, targetTable AS STRING) AS VOID
        LOCAL tablePath := AllTrim(targetTable) AS STRING
        IF String.IsNullOrEmpty(Path.GetExtension(tablePath))
            tablePath += ".DBF"
        ENDIF
        IF !Path.IsPathRooted(tablePath)
            LOCAL defaultPath := SetDefault() AS STRING
            IF String.IsNullOrEmpty(defaultPath)
                defaultPath := Directory.GetCurrentDirectory()
            ENDIF
            tablePath := Path.Combine(defaultPath, tablePath)
        ENDIF

        LOCAL tableAlias := Path.GetFileNameWithoutExtension(tablePath) AS STRING
        IF Used(tableAlias)
            (tableAlias)->DbCloseArea()
        ENDIF
        IF File.Exists(tablePath)
            IF SetSafety()
                THROW Error{"File exists: " + tablePath}
            ENDIF
            File.Delete(tablePath)
            VAR memoPath := Path.ChangeExtension(tablePath, ".FPT")
            IF File.Exists(memoPath)
                File.Delete(memoPath)
            ENDIF
            VAR indexPath := Path.ChangeExtension(tablePath, ".CDX")
            IF File.Exists(indexPath)
                File.Delete(indexPath)
            ENDIF
        ENDIF

        DbSelectArea(cursorName)
        VAR fieldList := DbStruct()
        LOCAL rowCount := (LONG)RecCount() AS LONG
        IF !DbCreate(tablePath, fieldList, "DBFVFP", TRUE, tableAlias)
            THROW Error{"Could not create SELECT INTO TABLE target: " + tablePath}
        ENDIF

        DbSelectArea(cursorName)
        DbGoTop()
        FOR LOCAL rowIndex := 1 AS LONG TO rowCount
            LOCAL rowValues := USUAL[]{fieldList:Length} AS USUAL[]
            FOR LOCAL columnIndex := 1 AS LONG TO fieldList:Length
                rowValues[columnIndex] := FieldGet((DWORD)columnIndex)
            NEXT
            AppendSelectResult(tableAlias, fieldList, rowValues)
            IF rowIndex < rowCount
                DbSkip(1)
            ENDIF
        NEXT

        DbSelectArea(tableAlias)
        RETURN

    STATIC METHOD SqlExpressionToFieldName(expr AS SqlExpressionContext) AS STRING
        // Convert an SQL expression context to a VFP-compatible field name
        // This method handles different types of expressions and generates appropriate field names

        LOCAL result AS STRING
        result := ""

        IF expr IS SqlNameExpressionContext VAR nameCtx
            // For name expressions, use the name part
            result := nameCtx:Name
        ELSEIF expr IS SqlAggregateExpressionContext VAR aggregate
            VAR functionName := IIF(aggregate:FunctionToken:Type == XTokenType.COUNT, ;
                "CNT", aggregate:FunctionToken:Text)
            VAR argumentName := "ROWS"
            IF aggregate:Argument IS SqlNameExpressionContext VAR aggregateName
                argumentName := aggregateName:Name
            ENDIF
            result := functionName + "_" + argumentName
        ELSEIF expr IS SqlFunctionCallExpressionContext VAR functionCall
            result := functionCall:FunctionToken:Text
        ELSEIF expr IS SqlCompositeExpressionContext VAR compCtx
            VAR expressionAggregates := List<SqlAggregateExpressionContext>{}
            CollectAggregates(expr, expressionAggregates)
            IF expressionAggregates:Count > 0
                result := "EXP"
            // For ordinary composite expressions, preserve the existing name rule.
            ELSEIF compCtx:Names:Count > 0
                result := compCtx:Names[0]:Name
            ELSE
                result := compCtx:ToString()
            ENDIF
        ELSEIF expr IS SqlParenExpressionContext
            // For parenthesized expressions, return a generic name
            result := "EXPR"
        ELSEIF expr IS SqlBinaryExpressionContext
            // For binary expressions, return a generic name
            result := "EXPR"
        ELSEIF expr IS SqlPrefixExpressionContext
            // For prefix expressions, return a generic name
            result := "EXPR"
        ELSE
            // For any other expression type, just get the expression
            result := expr:ToString()
        ENDIF

        // Clean up the field name to make it VFP-compatible
        // Remove any special characters that aren't allowed in VFP field names
        result := Regex.Replace(result, "[^a-zA-Z0-9_]", "_")

        // Ensure the field name starts with a letter or underscore
        IF result:Length > 0 .AND. !Char.IsLetter(result[0]) .AND. result[0] != c'_'
            result := "_" + result
        ENDIF

        // Limit the length to 10 characters
        IF result:Length > 10
            result := result:Substring(0, 10)
        ENDIF

        RETURN result

    PRIVATE STATIC METHOD ResolveSelectProjectionNames(expressions AS IList<SqlExpressionContext>, ;
        aliases AS IList<STRING>) AS List<STRING>
        LOCAL baseNames := List<STRING>{} AS List<STRING>
        LOCAL occurrenceCounts := Dictionary<STRING,INT>{StringComparer.OrdinalIgnoreCase} ;
            AS Dictionary<STRING,INT>
        FOR LOCAL i := 0 AS INT TO expressions:Count - 1
            LOCAL baseName AS STRING
            IF i < aliases:Count .AND. !String.IsNullOrWhiteSpace(aliases[i])
                baseName := aliases[i]:Trim()
            ELSE
                baseName := SqlExpressionToFieldName(expressions[i])
            ENDIF
            IF baseName:Length > 10
                baseName := baseName:Substring(0, 10)
            ENDIF
            baseNames:Add(baseName)
            LOCAL occurrenceCount := 0 AS INT
            IF occurrenceCounts:TryGetValue(baseName, OUT occurrenceCount)
                occurrenceCounts[baseName] := occurrenceCount + 1
            ELSE
                occurrenceCounts[baseName] := 1
            ENDIF
        NEXT

        // Reserve unique names first so a generated duplicate suffix cannot
        // collide with a separate projection that already has that name.
        LOCAL usedNames := HashSet<STRING>{StringComparer.OrdinalIgnoreCase} AS HashSet<STRING>
        FOREACH VAR baseName IN baseNames
            IF occurrenceCounts[baseName] == 1
                usedNames:Add(baseName)
            ENDIF
        NEXT
        LOCAL duplicateOrdinals := Dictionary<STRING,INT>{StringComparer.OrdinalIgnoreCase} ;
            AS Dictionary<STRING,INT>
        LOCAL result := List<STRING>{} AS List<STRING>
        FOREACH VAR baseName IN baseNames
            IF occurrenceCounts[baseName] == 1
                result:Add(baseName)
                LOOP
            ENDIF
            LOCAL ordinal := 0 AS INT
            duplicateOrdinals:TryGetValue(baseName, OUT ordinal)
            LOCAL candidate := SelectDuplicateProjectionName(baseName, ordinal) AS STRING
            DO WHILE usedNames:Contains(candidate)
                ordinal++
                candidate := SelectDuplicateProjectionName(baseName, ordinal)
            ENDDO
            duplicateOrdinals[baseName] := ordinal + 1
            usedNames:Add(candidate)
            result:Add(candidate)
        NEXT
        RETURN result

    PRIVATE STATIC METHOD SelectDuplicateProjectionName(baseName AS STRING, ordinal AS INT) AS STRING
        LOCAL suffixLetters := "ABCDEFGHIJKLMNOPQRSTUVWXYZ" AS STRING
        LOCAL value := ordinal AS INT
        LOCAL alphaSuffix := "" AS STRING
        DO WHILE value >= 0
            VAR remainder := value % 26
            alphaSuffix := suffixLetters:Substring(remainder, 1) + alphaSuffix
            value := (INT)(value / 26) - 1
        ENDDO
        VAR suffix := "_" + alphaSuffix
        VAR prefixLength := Math.Max(0, 10 - suffix:Length)
        RETURN baseName:Substring(0, Math.Min(baseName:Length, prefixLength)) + suffix

END CLASS

END NAMESPACE
