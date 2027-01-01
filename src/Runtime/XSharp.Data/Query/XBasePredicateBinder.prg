//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Reflection
USING XSharp.Data.Sql
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

// Execution-local values are never written into the parsed expression.
INTERNAL SEALED CLASS XBaseBoundValue INHERIT SqlLiteralExpressionContext
    INTERNAL Key AS OBJECT
    INTERNAL Range AS SqlRangeBounds
END CLASS

// Bind once per invocation. Read only compiler-generated storage, never user properties.
INTERNAL SEALED CLASS XBasePredicateBindings
    INTERNAL INITONLY ImplicitFields := RuntimeState.XBaseOptimizeImplicitFields AS LOGIC
    INTERNAL Block AS ICodeblock
    INTERNAL Filter AS LOGIC
    INTERNAL TrustedOrder AS LOGIC
    INTERNAL Values AS IReadOnlyDictionary<STRING, OBJECT>
    PRIVATE memory AS Dictionary<STRING, USUAL>
    PRIVATE checks AS List<Func<LOGIC>>

    INTERNAL METHOD Stable() AS LOGIC
        IF SELF:checks != NULL
            FOREACH VAR test IN SELF:checks
                IF !test()
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        RETURN TRUE

    INTERNAL METHOD ReadMemory(key AS STRING, value OUT USUAL) AS LOGIC
        IF SELF:Filter
            value := NIL
            RETURN FALSE
        ENDIF
        SELF:memory ??= Dictionary<STRING, USUAL>{StringComparer.OrdinalIgnoreCase}
        IF !SELF:memory:TryGetValue(key, OUT value)
            IF !XSharp.MemVar.TryGet(key, OUT value)
                RETURN FALSE
            ENDIF
            SELF:memory:Add(key, value)
            IF SELF:Block != NULL
                VAR snapshot := (OBJECT)value
                SELF:checks ??= List<Func<LOGIC>>{}
                SELF:checks:Add({ => XSharp.MemVar.TryGet(key, OUT VAR current) .AND. Object.Equals(snapshot, (OBJECT)current) })
            ENDIF
        ENDIF
        RETURN TRUE

    INTERNAL METHOD ReadLocal(key AS STRING, value OUT USUAL) AS LOGIC
        value := NIL
        LOCAL item AS OBJECT
        IF SELF:Values != NULL
            IF !SELF:Values:TryGetValue(key, OUT item) .OR. item == NULL
                RETURN FALSE
            ENDIF
        ELSE
            IF SELF:Block == NULL .OR. SELF:Block IS XSharp._Codeblock
                RETURN FALSE
            ENDIF
            VAR body := SELF:Block:GetType():GetProperty("Cb$Eval$")?:GetValue(SELF:Block) ASTYPE Delegate
            VAR target := body?:Target
            IF target == NULL .OR. !target:GetType():IsDefined(TYPEOF(System.Runtime.CompilerServices.CompilerGeneratedAttribute), FALSE)
                RETURN FALSE
            ENDIF
            LOCAL field AS FieldInfo
            TRY
                field := target:GetType():GetField(key, BindingFlags.Instance | BindingFlags.Public | BindingFlags.DeclaredOnly | BindingFlags.IgnoreCase)
            CATCH AS AmbiguousMatchException
                RETURN FALSE
            END TRY
            IF field == NULL .OR. !(field:FieldType == TYPEOF(INT) .OR. field:FieldType == TYPEOF(STRING) .OR. ;
               field:FieldType == TYPEOF(LOGIC) .OR. field:FieldType == TYPEOF(DATE) .OR. field:FieldType == TYPEOF(FLOAT))
                RETURN FALSE
            ENDIF
            item := field:GetValue(target)
            IF item == NULL
                RETURN FALSE
            ENDIF
            SELF:checks ??= List<Func<LOGIC>>{}
            SELF:checks:Add({ => Object.Equals(item, field:GetValue(target)) })
        ENDIF
        value := USUAL{item}
        RETURN TRUE
END CLASS

INTERNAL STATIC CLASS XBasePredicateBinder
    // The compiler recognizes abbreviated memory-variable qualifiers in several dialects.
    PRIVATE STATIC INITONLY ReservedAliases := HashSet<STRING>{<STRING>{ ;
        "M", "MEMV", "MEMVA", "MEMVAR", "_MEM", "_MEMV", "_MEMVA", "_MEMVAR", "_UNKNOWN"}, ;
        StringComparer.OrdinalIgnoreCase} AS HashSet<STRING>

    // Validate both sides before folding. A constant must never hide an unsafe binding.
    INTERNAL STATIC METHOD Bind(expression AS SqlExpressionContext, rdd AS IRdd) AS SqlExpressionContext
        RETURN BindPredicate(expression, rdd, XBasePredicateBindings{})

    INTERNAL STATIC METHOD BindPredicate(expression AS SqlExpressionContext, rdd AS IRdd, ;
        bindings AS XBasePredicateBindings) AS SqlExpressionContext
        VAR bound := BindExpression(expression, rdd, bindings)
        IF bindings:Block == NULL .OR. bound != NULL
            RETURN bound
        ENDIF
        // Only a false leading conjunction suppresses the rest of the block.
        // Never skip over an unknown term to reach a later indexable test.
        IF !(SqlExpressionContext.Unwrap(expression) IS SqlLogicExpressionContext VAR pair) .OR. pair:Op:Type != XTokenType.AND
            RETURN NULL
        ENDIF
        VAR terms := List<SqlExpressionContext>{}
        QueryOptimizer.FlattenLogicalTerms(expression, XTokenType.AND, terms)
        bound := NULL
        FOREACH VAR term IN terms
            VAR nextTerm := BindExpression(term, rdd, bindings)
            IF nextTerm == NULL
                EXIT
            ENDIF
            bound := IIF(bound == NULL, nextTerm, (SqlExpressionContext)SqlLogicExpressionContext{}{Left := bound, Op := pair:Op, Right := nextTerm})
        NEXT
        RETURN bound

    PRIVATE STATIC METHOD BindExpression(expression AS SqlExpressionContext, rdd AS IRdd, ;
        bindings AS XBasePredicateBindings) AS SqlExpressionContext
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLiteralExpressionContext VAR literal
            RETURN IIF(literal:Token:Type == XTokenType.TRUE_CONST .OR. literal:Token:Type == XTokenType.FALSE_CONST, literal, NULL)
        ENDIF
        IF expression IS SqlPrefixExpressionContext VAR prefix .AND. ;
           ExpressionAnalysis.CanonicalOperator(prefix:Op:Type) == XTokenType.NOT
            RETURN Negate(BindExpression(prefix:Expr, rdd, bindings))
        ENDIF
        IF expression IS SqlLogicExpressionContext VAR pair
            VAR op := pair:Op:Type
            VAR lhs := BindExpression(pair:Left, rdd, bindings)
            VAR rhs := BindExpression(pair:Right, rdd, bindings)
            IF lhs == NULL .OR. rhs == NULL .OR. ;
               (op != XTokenType.AND .AND. op != XTokenType.OR .AND. op != XTokenType.LOGIC_XOR)
                RETURN NULL
            ENDIF
            IF op == XTokenType.AND .AND. lhs IS SqlCompareExpressionContext VAR a .AND. rhs IS SqlCompareExpressionContext VAR b .AND. ;
               a:Right IS XBaseBoundValue VAR first .AND. b:Right IS XBaseBoundValue VAR second .AND. ;
               first:Range != NULL .AND. second:Range != NULL .AND. first:Range:FieldName == second:Range:FieldName
                VAR bounds := second:Range
                IF (!bounds:HasLower .OR. QueryOptimizer.MergeRangeBound(first:Range, ;
                    IIF(bounds:LowerInclusive, XTokenType.GTE, XTokenType.GT), bounds:LowerValue)) .AND. ;
                   (!bounds:HasUpper .OR. QueryOptimizer.MergeRangeBound(first:Range, ;
                    IIF(bounds:UpperInclusive, XTokenType.LTE, XTokenType.LT), bounds:UpperValue))
                    RETURN lhs
                ENDIF
            ENDIF
            IF lhs IS SqlLiteralExpressionContext VAR leftValue
                RETURN Fold(op, leftValue, rhs)
            ENDIF
            IF rhs IS SqlLiteralExpressionContext VAR rightValue
                RETURN Fold(op, rightValue, lhs)
            ENDIF
            IF lhs != pair:Left .OR. rhs != pair:Right
                RETURN SqlLogicExpressionContext{}{Left := lhs, Op := pair:Op, Right := rhs}
            ENDIF
            RETURN pair
        ENDIF
        IF expression IS SqlNameExpressionContext VAR name
            VAR pos := FieldPosition(name, rdd, bindings:ImplicitFields)
            IF pos > 0 .AND. rdd:GetField(pos):FieldType == DbFieldType.Logic
                VAR token := XToken{NULL, XTokenType.TRUE_CONST, 0, 0, NULL, XChannel.Default}
                expression := SqlCompareExpressionContext{}{Left := name, Op := XToken{NULL, XTokenType.EQ, 0, 0, NULL, XChannel.Default}, ;
                    Right := SqlLiteralExpressionContext{}{Token := token}}
            ENDIF
        ENDIF
        IF expression IS SqlCompareExpressionContext VAR cmp
            RETURN BindComparison(cmp, rdd, bindings)
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD Fold(op AS XTokenType, literal AS SqlLiteralExpressionContext, ;
        other AS SqlExpressionContext) AS SqlExpressionContext
        VAR value := literal:Token:Type == XTokenType.TRUE_CONST
        IF op == XTokenType.LOGIC_XOR
            RETURN IIF(value, Negate(other), other)
        ENDIF
        IF (op == XTokenType.AND .AND. !value) .OR. (op == XTokenType.OR .AND. value)
            RETURN literal
        ENDIF
        RETURN other

    PRIVATE STATIC METHOD Negate(expression AS SqlExpressionContext) AS SqlExpressionContext
        IF expression == NULL
            RETURN NULL
        ENDIF
        IF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN prefix:Expr
        ENDIF
        IF expression IS SqlLiteralExpressionContext VAR literal
            VAR kind := IIF(literal:Token:Type == XTokenType.TRUE_CONST, XTokenType.FALSE_CONST, XTokenType.TRUE_CONST)
            RETURN SqlLiteralExpressionContext{}{Token := XToken{NULL, kind, 0, 0, NULL, XChannel.Default}}
        ENDIF
        RETURN SqlPrefixExpressionContext{}{Op := XToken{NULL, XTokenType.NOT, 0, 0, NULL, XChannel.Default}, Expr := expression}

    PRIVATE STATIC METHOD BindComparison(cmp AS SqlCompareExpressionContext, rdd AS IRdd, ;
        bindings AS XBasePredicateBindings) AS SqlExpressionContext
        VAR op := ExpressionAnalysis.CanonicalOperator(cmp:Op:Type)
        VAR negate := op == XTokenType.NEQ
        IF !negate .AND. op != XTokenType.EQ .AND. op != XTokenType.EEQ .AND. !QueryOptimizer.IsRangeOperator(op)
            RETURN NULL
        ENDIF
        VAR lhs := SqlExpressionContext.Unwrap(cmp:Left)
        VAR rhs := SqlExpressionContext.Unwrap(cmp:Right)
        IF op == XTokenType.EQ .OR. op == XTokenType.EEQ
            LOCAL simple := NULL AS SqlExpressionContext
            IF lhs IS SqlFunctionCallExpressionContext VAR leftCall
                simple := BindFunction(leftCall, rhs, cmp:Op, rdd, bindings:ImplicitFields)
            ELSEIF rhs IS SqlFunctionCallExpressionContext VAR rightCall
                simple := BindFunction(rightCall, lhs, cmp:Op, rdd, bindings:ImplicitFields)
            ENDIF
            IF simple != NULL
                RETURN simple
            ENDIF
        ENDIF
        IF !negate .AND. RuntimeState.SqlOptimizeExpressionIndexes
            IF IsKeyExpression(lhs)
                RETURN BindKey(lhs, rhs, cmp:Op, op, rdd, bindings)
            ELSEIF IsKeyExpression(rhs)
                RETURN BindKey(rhs, lhs, cmp:Op, QueryOptimizer.ReverseComparison(op), rdd, bindings)
            ENDIF
        ENDIF
        VAR pos := FieldPosition(lhs, rdd, bindings:ImplicitFields)
        VAR fieldOnLeft := pos > 0
        IF !fieldOnLeft
            pos := FieldPosition(rhs, rdd, bindings:ImplicitFields)
            IF pos <= 0
                RETURN NULL
            ENDIF
        ENDIF
        VAR name := (SqlNameExpressionContext)IIF(fieldOnLeft, lhs, rhs)
        VAR field := rdd:GetField(pos)
        VAR bound := BindField(name, rdd, field)
        IF bound == NULL
            RETURN NULL
        ENDIF
        VAR operand := IIF(fieldOnLeft, rhs, lhs)
        IF (field:FieldType == DbFieldType.Integer .OR. field:FieldType == DbFieldType.Number) .AND. ;
           ExpressionAnalysis.TryExtractIntLiteral(operand, OUT VAR _)
            IF !negate .AND. bound == name
                RETURN cmp
            ENDIF
        ELSE
            LOCAL raw AS USUAL
            IF operand IS SqlNameExpressionContext VAR variable
                IF !TryValue(variable, rdd, bindings, OUT raw) .OR. !MatchesType(field, raw)
                    RETURN NULL
                ENDIF
            ELSEIF operand IS SqlLiteralExpressionContext VAR constant .AND. field:FieldType == DbFieldType.Logic .AND. ;
                   (constant:Token:Type == XTokenType.TRUE_CONST .OR. constant:Token:Type == XTokenType.FALSE_CONST)
                raw := constant:Token:Type == XTokenType.TRUE_CONST
            ELSEIF operand IS SqlLiteralExpressionContext VAR text .AND. field:FieldType == DbFieldType.Character .AND. ;
                   text:Token:Type == XTokenType.STRING_CONST
                VAR decoded := text:DecodeString()
                IF decoded == NULL
                    RETURN NULL
                ENDIF
                raw := decoded
            ELSEIF field:FieldType == DbFieldType.Date .AND. operand IS SqlLiteralExpressionContext VAR literal .AND. ;
                   ExpressionAnalysis.TryDateLiteral(literal, OUT VAR day)
                raw := DATE{day}
            ELSEIF field:FieldType == DbFieldType.Number .AND. field:Decimals > 0 .AND. ;
                   ExpressionAnalysis.TryDecimalLiteral(operand, OUT VAR number)
                raw := number
            ELSE
                RETURN NULL
            ENDIF
            IF field:FieldType == DbFieldType.Character .OR. field:FieldType == DbFieldType.Logic
                IF !negate .AND. op != XTokenType.EQ .AND. op != XTokenType.EEQ
                    RETURN NULL
                ENDIF
                // An unwritten logical field reads as false but may have a blank key.
                IF field:FieldType == DbFieldType.Logic .AND. !(LOGIC)raw
                    negate := !negate
                    raw := TRUE
                ENDIF
                VAR equality := SqlBoundEquality{}{Field := field, Key := (OBJECT)raw}
                IF field:FieldType == DbFieldType.Character .AND. ;
                   !BindCharacter(equality, rdd, (STRING)raw, op == XTokenType.EEQ, fieldOnLeft)
                    RETURN NULL
                ENDIF
                operand := equality
                fieldOnLeft := TRUE
            ELSE
                IF !SqlSelectIndexTerms.SelectKeyValue(field, raw, OUT VAR key)
                    RETURN NULL
                ENDIF
                operand := XBaseBoundValue{}{Key := key}
            ENDIF
        ENDIF
        VAR token := IIF(negate, XToken{NULL, XTokenType.EQ, 0, 0, NULL, XChannel.Default}, cmp:Op)
        LOCAL comparison := SqlCompareExpressionContext{}{Left := IIF(fieldOnLeft, bound, operand), Op := token, ;
            Right := IIF(fieldOnLeft, operand, bound)} AS SqlExpressionContext
        RETURN IIF(negate, Negate(comparison), comparison)

    PRIVATE STATIC METHOD IsKeyExpression(expr AS SqlExpressionContext) AS LOGIC
        RETURN expr IS SqlBinaryExpressionContext .OR. expr IS SqlFunctionCallExpressionContext .OR. ;
            (expr IS SqlPrefixExpressionContext .AND. ;
            ExpressionAnalysis.IndexLiteral(expr, TRUE) == NULL)

    PRIVATE STATIC METHOD BindKey(expr AS SqlExpressionContext, operand AS SqlExpressionContext, token AS XToken, ;
        op AS XTokenType, rdd AS IRdd, bindings AS XBasePredicateBindings) AS SqlExpressionContext
        IF !ExpressionIndexKey.TryBind(expr, rdd, NULL, OUT VAR source, OUT VAR shape, bindings:ImplicitFields) .OR. ;
           !QueryOptimizer.MatchExpressionOrder(rdd, source, FALSE, shape:Kind, shape:Width, OUT VAR target)
            RETURN NULL
        ENDIF
        LOCAL key AS OBJECT
        VAR tag := target:ExpressionOrder
        IF tag:ExpressionType == "C" .AND. (op == XTokenType.EQ .OR. op == XTokenType.EEQ) .AND. ;
           operand IS SqlLiteralExpressionContext VAR literal .AND. literal:Token:Type == XTokenType.STRING_CONST
            VAR text := literal:DecodeString()
            IF text == NULL .OR. text:Length != tag:KeySize .OR. !QueryOptimizer.IsPrintableAscii(text) .OR. ;
               !SqlKeySemantics.IsMachineCollation() .OR. RuntimeState.CollationMode != CollationMode.Ordinal
                RETURN NULL
            ENDIF
            key := text
        ELSEIF tag:ExpressionType == "N" .AND. RuntimeState.FloatDelta == 0
            key := NumericBound(operand, rdd, bindings)
            IF key == NULL
                RETURN NULL
            ENDIF
        ELSE
            RETURN NULL
        ENDIF
        VAR bounds := SqlRangeBounds{}{TableName := rdd:Alias, FieldName := target:CanonicalExpression, Target := target}
        IF op == XTokenType.EQ .OR. op == XTokenType.EEQ
            QueryOptimizer.MergeRangeBound(bounds, XTokenType.GTE, key)
            op := XTokenType.LTE
        ENDIF
        QueryOptimizer.MergeRangeBound(bounds, op, key)
        RETURN SqlCompareExpressionContext{}{Left := expr, Op := token, Right := XBaseBoundValue{}{Range := bounds}}

    PRIVATE STATIC METHOD NumericBound(operand AS SqlExpressionContext, rdd AS IRdd, bindings AS XBasePredicateBindings) AS OBJECT
        LOCAL key AS REAL8
        IF ExpressionAnalysis.TryExtractIntLiteral(operand, OUT VAR number)
            key := number
        ELSEIF operand IS SqlNameExpressionContext VAR variable
            IF !TryValue(variable, rdd, bindings, OUT VAR raw) .OR. ;
               (UsualType(raw) != __UsualType.Long .AND. UsualType(raw) != __UsualType.Float)
                RETURN NULL
            ENDIF
            key := (REAL8)raw
        ELSEIF !ExpressionAnalysis.TryDecimalLiteral(operand, OUT key)
            RETURN NULL
        ENDIF
        IF !QueryOptimizer.IsExactNumber(key)
            RETURN NULL
        ENDIF
        RETURN key

    PRIVATE STATIC METHOD BindFunction(call AS SqlFunctionCallExpressionContext, operand AS SqlExpressionContext, ;
        op AS XToken, rdd AS IRdd, implicitFields AS LOGIC) AS SqlExpressionContext
        IF call:Exprs:Count < 1 .OR. call:Exprs:Count > 2 .OR. !(operand IS SqlLiteralExpressionContext VAR literal) .OR. ;
           literal:Token:Type != XTokenType.STRING_CONST .OR. !SqlKeySemantics.IsMachineCollation() .OR. ;
           RuntimeState.CollationMode != CollationMode.Ordinal
            RETURN NULL
        ENDIF
        VAR argument := SqlExpressionContext.Unwrap(call:Exprs[0])
        VAR pos := FieldPosition(argument, rdd, implicitFields)
        IF pos <= 0
            RETURN NULL
        ENDIF
        VAR field := rdd:GetField(pos)
        VAR name := BindField((SqlNameExpressionContext)argument, rdd, field)
        IF name == NULL
            RETURN NULL
        ENDIF
        // Promote a copy so a cached expression can be bound against another area.
        VAR kind := SQLParser.LookupFunction(call:FunctionToken:Text)
        VAR fn := SqlFunctionCallExpressionContext{}{FunctionToken := XToken{NULL, kind, 0, 0, NULL, XChannel.Default}}
        fn:Exprs:Add(name)
        IF call:Exprs:Count == 2
            fn:Exprs:Add(call:Exprs[1])
        ENDIF
        VAR aliases := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
        aliases[rdd:Alias] := rdd:Alias
        IF !QueryOptimizer.TryExtractFunctionTarget(fn, aliases, OUT VAR target) .OR. ;
           !QueryOptimizer.TryBuildTargetMetadata(target, OUT VAR meta)
            RETURN NULL
        ENDIF
        VAR text := literal:DecodeString()
        IF text == NULL .OR. text:Length != meta:FieldLength .OR. !QueryOptimizer.IsPrintableAscii(text)
            RETURN NULL
        ENDIF
        VAR equality := SqlBoundEquality{}{Field := field, Key := text, Target := target}
        RETURN SqlCompareExpressionContext{}{Left := fn, Op := op, Right := equality}

    PRIVATE STATIC METHOD BindCharacter(equality AS SqlBoundEquality, rdd AS IRdd, text AS STRING, ;
        strict AS LOGIC, fieldOnLeft AS LOGIC) AS LOGIC
        VAR field := equality:Field
        IF field:IsBinary .OR. !SqlKeySemantics.IsMachineCollation() .OR. !QueryOptimizer.IsPrintableAscii(text)
            RETURN FALSE
        ENDIF
        // SET EXACT OFF compares the length of the right operand. Keep the
        // original direction when refining a padded or prefix CDX key.
        VAR pad := strict .OR. RuntimeState.Exact
        // Linguistic ordering can interleave "AB" and "ab" within a prefix.
        IF !pad .AND. text:Length < field:Length .AND. RuntimeState.CollationMode != CollationMode.Ordinal
            RETURN FALSE
        ENDIF
        IF QueryOptimizer.PrepareCharacterEquality(text, field:Length, pad, OUT VAR key) != SqlSeekValueStatus.Valid
            RETURN FALSE
        ENDIF
        equality:Key := key
        equality:Refine := { =>
            VAR actual := (STRING)rdd:GetValue(field:Ordinal)
            IF strict
                RETURN String.Equals(actual, text, StringComparison.Ordinal)
            ENDIF
            RETURN IIF(fieldOnLeft, __StringEquals(actual, text), __StringEquals(text, actual))
        }
        RETURN TRUE

    PRIVATE STATIC METHOD MatchesType(field AS RddFieldInfo, value AS USUAL) AS LOGIC
        SWITCH field:FieldType
        CASE DbFieldType.Integer
            RETURN UsualType(value) == __UsualType.Long
        CASE DbFieldType.Number
            RETURN UsualType(value) == __UsualType.Long .OR. UsualType(value) == __UsualType.Float
        CASE DbFieldType.Character
            RETURN UsualType(value) == __UsualType.String
        CASE DbFieldType.Logic
            RETURN UsualType(value) == __UsualType.Logic
        CASE DbFieldType.Date
            RETURN UsualType(value) == __UsualType.Date
        END SWITCH
        RETURN FALSE

    PRIVATE STATIC METHOD TryValue(name AS SqlNameExpressionContext, rdd AS IRdd, ;
        bindings AS XBasePredicateBindings, value OUT USUAL) AS LOGIC
        value := NIL
        VAR key := Identifier(name:Name)
        IF name:Tokens?:Count == 1
            RETURN rdd:FieldIndex(key) == 0 .AND. bindings:ReadLocal(key, OUT value)
        ENDIF
        IF name:Tokens == NULL .OR. name:Tokens:Count != 3 .OR. ;
           !(String.Equals(name:Table, "M", StringComparison.OrdinalIgnoreCase) .OR. ;
             String.Equals(name:Table, "MEMVAR", StringComparison.OrdinalIgnoreCase) .OR. ;
             String.Equals(name:Table, "_MEMVAR", StringComparison.OrdinalIgnoreCase)) .OR. ;
           (name:Tokens[1]:Type != XTokenType.DOT .AND. name:Tokens[1]:Type != XTokenType.ALIAS)
            RETURN FALSE
        ENDIF
        RETURN bindings:ReadMemory(key, OUT value)

    INTERNAL STATIC METHOD FieldPosition(expression AS SqlExpressionContext, rdd AS IRdd, implicitFields AS LOGIC) AS INT
        IF expression IS SqlNameExpressionContext VAR name .AND. TargetsCurrentArea(name, rdd:Alias, implicitFields)
            RETURN rdd:FieldIndex(Identifier(name:Name))
        ENDIF
        RETURN 0

    PRIVATE STATIC METHOD BindField(name AS SqlNameExpressionContext, rdd AS IRdd, field AS RddFieldInfo) AS SqlExpressionContext
        VAR integral := field:FieldType == DbFieldType.Integer .AND. field:Length == 4
        VAR numericKey := field:FieldType == DbFieldType.Number .AND. RuntimeState.FloatDelta == 0
        IF field:IsNullable .OR. !(integral .OR. numericKey .OR. field:FieldType == DbFieldType.Date .OR. ;
           field:FieldType == DbFieldType.Logic .OR. field:FieldType == DbFieldType.Character)
            RETURN NULL
        ENDIF

        // Give the index planner one physical field identity without changing the parsed tree.
        VAR physical := String.Equals(name:Name, field:Name, StringComparison.OrdinalIgnoreCase)
        IF physical .AND. String.Equals(name:Table, rdd:Alias, StringComparison.OrdinalIgnoreCase)
            RETURN name
        ENDIF
        IF !physical .AND. rdd:FieldIndex(field:Name) != field:Ordinal
            RETURN NULL
        ENDIF
        RETURN SqlNameExpressionContext{}{Table := rdd:Alias, Name := field:Name, Tokens := name:Tokens}

    PRIVATE STATIC METHOD Identifier(text AS STRING) AS STRING
        RETURN IIF(text:StartsWith("@@", StringComparison.Ordinal), text:Substring(2), text)

    PRIVATE STATIC METHOD TargetsCurrentArea(name AS SqlNameExpressionContext, current AS STRING, implicitFields AS LOGIC) AS LOGIC
        IF name:Tokens == NULL
            RETURN FALSE
        ENDIF
        IF name:Tokens:Count == 1
            RETURN implicitFields .AND. String.IsNullOrEmpty(name:Table)
        ENDIF
        IF name:Tokens:Count != 3
            RETURN FALSE
        ENDIF
        VAR separator := name:Tokens[1]:Type
        VAR qualifier := Identifier(name:Table)
        IF separator == XTokenType.ALIAS .AND. ;
           (String.Equals(qualifier, "FIELD", StringComparison.OrdinalIgnoreCase) .OR. ;
            String.Equals(qualifier, "_FIELD", StringComparison.OrdinalIgnoreCase))
            RETURN TRUE
        ENDIF
        RETURN (separator == XTokenType.ALIAS .OR. (implicitFields .AND. separator == XTokenType.DOT)) .AND. ;
            String.Equals(qualifier, current, StringComparison.OrdinalIgnoreCase) .AND. !ReservedAliases:Contains(qualifier)
END CLASS

END NAMESPACE
