// Context.prg
// Created by    : nikos
// Creation Date : 11/15/2025 11:05:07 PM
// Created for   :
// WorkStation   : DESKTOP-TJFSDLK

USING System
USING System.Collections.Generic
USING System.Text
USING System.Diagnostics
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Parsers

ABSTRACT CLASS SqlExpressionContext
    CONSTRUCTOR()
        RETURN

    ABSTRACT METHOD RenderString(sb AS StringBuilder) AS VOID
    OVERRIDE METHOD ToString() AS STRING
        VAR sb := StringBuilder{}
        SELF:RenderString(sb)
        RETURN sb:ToString()

    STATIC METHOD RenderToken(sb AS StringBuilder, token AS XToken) AS VOID
        IF token != NULL
            sb:Append(token:Leadingws)
            sb:Append(token:Text)
        ENDIF

    STATIC METHOD AppendLiteralValue(sb AS StringBuilder, value AS USUAL) AS VOID
        IF IsNil(value) .OR. value:IsNull
            sb:Append(".NULL.")
            RETURN
        ENDIF
        VAR boxed := (OBJECT)value
        VAR valueType := UsualType(boxed)
        SWITCH valueType
        CASE __UsualType.String
        CASE __UsualType.Memo
            sb:Append("'")
            sb:Append(((STRING)boxed):Replace("'", "''"))
            sb:Append("'")
        CASE __UsualType.Logic
            sb:Append(IIF((LOGIC)boxed, ".T.", ".F."))
        CASE __UsualType.Date
            sb:Append("{^")
            sb:Append(((DATE)boxed):ToString("yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture))
            sb:Append("}")
        CASE __UsualType.DateTime
            sb:Append("{^")
            sb:Append(((System.DateTime)boxed):ToString("yyyy-MM-dd HH:mm:ss.fff", System.Globalization.CultureInfo.InvariantCulture))
            sb:Append("}")
        OTHERWISE
            IF valueType == __UsualType.Byte .OR. valueType == __UsualType.ShortInt .OR. ;
               valueType == __UsualType.Word .OR. valueType == __UsualType.Long .OR. ;
               valueType == __UsualType.DWord .OR. valueType == __UsualType.Int64 .OR. ;
               valueType == __UsualType.UInt64 .OR. valueType == __UsualType.Real4 .OR. ;
               valueType == __UsualType.Real8 .OR. valueType == __UsualType.Float .OR. ;
               valueType == __UsualType.Decimal .OR. ;
               valueType == __UsualType.Currency
                sb:Append(Convert.ToString(boxed, System.Globalization.CultureInfo.InvariantCulture))
            ELSE
                THROW Error{"Unsupported value type in SQL literal formatting"}
            ENDIF
        END SWITCH
        RETURN

    /// Visits immediate child expression nodes within the same query scope.
    /// Subquery SELECT bodies are separate scopes and are not visited here.
    VIRTUAL METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        RETURN

    VIRTUAL METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        // Default implementation calls RenderString; override in derived classes as needed
        SELF:RenderString(sb)
        RETURN

    VIRTUAL METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        // Default implementation returns empty list; override in derived classes as needed
        RETURN List<STRING>{}

    METHOD ToResolvedString(tableAliases AS IDictionary<STRING,STRING>) AS STRING
        VAR sb := StringBuilder{}
        SELF:RenderStringWithFieldResolution(sb, tableAliases)
        RETURN sb:ToString()
END CLASS

CLASS SqlSimpleExpressionContext INHERIT SqlExpressionContext
    PROPERTY Tokens AS IList<XToken> AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        FOREACH VAR t IN Tokens
            RenderToken(sb, t)
        NEXT
END CLASS

/// A literal has a single token with known SQL value semantics. Simple
/// expressions are reserved for opaque macro-compiler input.
CLASS SqlLiteralExpressionContext INHERIT SqlExpressionContext
    PROPERTY Token AS XToken AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, Token)
END CLASS

/// A comparison-chain operator is syntax, not an opaque macro expression.
CLASS SqlOperatorExpressionContext INHERIT SqlExpressionContext
    PROPERTY Token AS XToken AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, Token)
END CLASS

CLASS SqlWildcardExpressionContext INHERIT SqlExpressionContext
    // An optional table alias restricts expansion to that FROM source.
    PROPERTY Table AS STRING AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        IF !String.IsNullOrEmpty(Table)
            sb:Append(Table)
            sb:Append(".")
        ENDIF
        sb:Append("*")
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderString(sb)
END CLASS

CLASS SqlNameExpressionContext INHERIT SqlExpressionContext
    PROPERTY Tokens AS IList<XToken> AUTO
    PROPERTY Table AS STRING AUTO
    PROPERTY Name AS STRING AUTO
    CONSTRUCTOR()
        RETURN

    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        IF Tokens != NULL
            FOREACH VAR token IN Tokens
                RenderToken(sb, token)
            NEXT
        ENDIF

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF !String.IsNullOrEmpty(Table)
            // If we have a table qualifier, convert TABLE.FIELD to TABLE->FIELD
            IF Tokens:Count > 0
                sb:Append(Tokens[0]:Leadingws)
            ENDIF
            LOCAL tableName AS STRING
            IF !tableAliases:TryGetValue(Table, OUT tableName)
                tableName := Table
            ENDIF
            sb:Append(tableName)
            sb:Append("->")
            sb:Append(Name)
        ELSE
            // For unqualified fields, we need to resolve them based on available tables
            VAR matchingTables := List<STRING>{}
            FOREACH VAR table IN tableAliases:Values
                IF FieldInTable(table, Name)
                    matchingTables:Add(table)
                ENDIF
            NEXT

            IF matchingTables:Count == 0
                // Field doesn't exist in any table - just output the name
                sb:Append(Name)
            ELSEIF matchingTables:Count == 1
                // Field exists in exactly one table - use that table
                sb:Append(matchingTables[0])
                sb:Append("->")
                sb:Append(Name)
            ELSE
                // Field exists in multiple tables - raise an error
                THROW Error{ei"Ambiguous field reference '{Name}' exists in multiple tables: {String.Join(\", \", matchingTables)}"}
            ENDIF
        ENDIF

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        // If we have a table qualifier, add that table to dependencies
        IF !String.IsNullOrEmpty(Table)
            LOCAL tableName AS STRING
            IF !tableAliases:TryGetValue(Table, OUT tableName)
                tableName := Table
            ENDIF
            result:Add(tableName)
        ELSE
            // For unqualified fields, find which tables contain this field
            VAR matchingTables := List<STRING>{}
            FOREACH VAR table IN tableAliases:Values
                IF FieldInTable(table, Name)
                    matchingTables:Add(table)
                ENDIF
            NEXT

            // Add all matching tables to dependencies
            result:AddRange(matchingTables)
        ENDIF
        RETURN result

    /// Helper method to check if a field exists in a table
    PRIVATE STATIC METHOD FieldInTable(tableName AS STRING, fieldName AS STRING) AS LOGIC
        IF String.Equals(Alias(), tableName, StringComparison.OrdinalIgnoreCase)
            RETURN FieldPos(fieldName) > 0
        ENDIF

        VAR area := RuntimeState.Workareas:FindAlias(tableName)
        IF area > 0
            RETURN (tableName)->FieldPos(fieldName) > 0
        ENDIF

        RETURN FALSE
END CLASS

/// Aggregate call represented in the expression tree so SELECT, HAVING, and
/// ORDER BY consumers can distinguish it from an ordinary scalar function.
CLASS SqlAggregateExpressionContext INHERIT SqlExpressionContext
    PROPERTY FunctionToken AS XToken AUTO
    PROPERTY Argument AS SqlExpressionContext AUTO
    PROPERTY IsStar AS LOGIC AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Argument != NULL
            visitor(SELF:Argument)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, FunctionToken)
        sb:Append("(")
        IF IsStar
            sb:Append("*")
        ELSEIF Argument != NULL
            Argument:RenderString(sb)
        ENDIF
        sb:Append(")")
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        RenderToken(sb, FunctionToken)
        sb:Append("(")
        IF IsStar
            sb:Append("*")
        ELSEIF Argument != NULL
            Argument:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(")")
    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        IF Argument != NULL
            RETURN Argument:GetTableDependencies(tableAliases)
        ENDIF
        RETURN List<STRING>{}
END CLASS

CLASS SqlCompositeExpressionContext INHERIT SqlExpressionContext
    PROPERTY Exprs AS IList<SqlExpressionContext> AUTO
    PROPERTY Names AS IList<SqlNameExpressionContext> AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Exprs != NULL
            FOREACH VAR child IN SELF:Exprs
                IF child != NULL
                    visitor(child)
                ENDIF
            NEXT
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        FOREACH VAR e IN Exprs
            e:RenderString(sb)
        NEXT

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        FOREACH VAR e IN Exprs
            e:RenderStringWithFieldResolution(sb, tableAliases)
        NEXT

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        FOREACH VAR e IN Exprs
            VAR deps := e:GetTableDependencies(tableAliases)
            FOREACH VAR dep IN deps
                IF !result:Contains(dep)
                    result:Add(dep)
                ENDIF
            NEXT
        NEXT
        RETURN result
END CLASS

/// Scalar function call whose inherited expression list contains its arguments.
CLASS SqlFunctionCallExpressionContext INHERIT SqlCompositeExpressionContext
    PROPERTY FunctionToken AS XToken AUTO
    CONSTRUCTOR()
        SELF:Exprs := List<SqlExpressionContext>{}
        SELF:Names := List<SqlNameExpressionContext>{}
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SELF:RenderFunctionCall(sb, NULL)
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, ;
        tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderFunctionCall(sb, tableAliases)

    PRIVATE METHOD RenderFunctionCall(sb AS StringBuilder, ;
        tableAliases AS IDictionary<STRING,STRING>) AS VOID
        RenderToken(sb, FunctionToken)
        sb:Append("(")
        FOR LOCAL argumentIndex := 0 AS INT TO Exprs:Count - 1
            IF argumentIndex > 0
                sb:Append(", ")
            ENDIF
            SELF:AppendArgument(sb, argumentIndex, tableAliases)
        NEXT
        sb:Append(")")

    PRIVATE METHOD AppendArgument(sb AS StringBuilder, argumentIndex AS INT, ;
        tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF tableAliases == NULL
            Exprs[argumentIndex]:RenderString(sb)
        ELSE
            Exprs[argumentIndex]:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF

END CLASS

CLASS SqlParenExpressionContext INHERIT SqlExpressionContext
    PROPERTY Open AS XToken AUTO
    PROPERTY Expr AS SqlExpressionContext AUTO
    PROPERTY Close AS XToken AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Expr != NULL
            visitor(SELF:Expr)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, Open)
        Expr:RenderString(sb)
        RenderToken(sb, Close)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        RenderToken(sb, Open)
        Expr:RenderStringWithFieldResolution(sb, tableAliases)
        RenderToken(sb, Close)

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        RETURN Expr:GetTableDependencies(tableAliases)
END CLASS

CLASS SqlBinaryExpressionContext INHERIT SqlExpressionContext
    PROPERTY Left AS SqlExpressionContext AUTO
    PROPERTY Op AS XToken AUTO
    PROPERTY Right AS SqlExpressionContext AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Left != NULL
            visitor(SELF:Left)
        ENDIF
        IF SELF:Right != NULL
            visitor(SELF:Right)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        Left:RenderString(sb)
        RenderToken(sb, Op)
        Right:RenderString(sb)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        Left:RenderStringWithFieldResolution(sb, tableAliases)
        RenderToken(sb, Op)
        Right:RenderStringWithFieldResolution(sb, tableAliases)

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        VAR leftDeps := Left:GetTableDependencies(tableAliases)
        VAR rightDeps := Right:GetTableDependencies(tableAliases)

        // Add dependencies from left expression
        FOREACH VAR dep IN leftDeps
            IF !result:Contains(dep)
                result:Add(dep)
            ENDIF
        NEXT

        // Add dependencies from right expression
        FOREACH VAR dep IN rightDeps
            IF !result:Contains(dep)
                result:Add(dep)
            ENDIF
        NEXT

        RETURN result
END CLASS

CLASS SqlPrefixExpressionContext INHERIT SqlExpressionContext
    PROPERTY Op AS XToken AUTO
    PROPERTY Expr AS SqlExpressionContext AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Expr != NULL
            visitor(SELF:Expr)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, Op)
        Expr:RenderString(sb)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        RenderToken(sb, Op)
        Expr:RenderStringWithFieldResolution(sb, tableAliases)

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        RETURN Expr:GetTableDependencies(tableAliases)
END CLASS

CLASS SqlLogicExpressionContext INHERIT SqlBinaryExpressionContext
    CONSTRUCTOR()
        RETURN
END CLASS

CLASS SqlCompareExpressionContext INHERIT SqlBinaryExpressionContext
    CONSTRUCTOR()
        RETURN
END CLASS

/// Shared expression node for scalar, EXISTS, IN, and quantified subqueries.
/// LeadingToken identifies the form: LPAREN for scalar expressions and the
/// introducing keyword for predicates.
CLASS SqlSubqueryExpressionContext INHERIT SqlExpressionContext
    PROPERTY LeadingToken AS XToken AUTO
    PROPERTY ValueExpression AS SqlExpressionContext AUTO
    PROPERTY Op AS XToken AUTO
    PROPERTY Subquery AS FoxSelectContext AUTO
    PROPERTY IsNegated AS LOGIC AUTO
    PROPERTY HasRows AS LOGIC AUTO
    PROPERTY Value AS USUAL AUTO
    PROPERTY ResultFieldDefinition AS ARRAY AUTO
    PROPERTY Values AS IList<USUAL> AUTO
    PROPERTY IsPrepared AS LOGIC AUTO

    CONSTRUCTOR()
        Values := NULL
        RETURN

    METHOD IsScalar() AS LOGIC
        RETURN LeadingToken != NULL .AND. LeadingToken:Type == XTokenType.LPAREN

    METHOD IsExists() AS LOGIC
        RETURN LeadingToken != NULL .AND. LeadingToken:Type == XTokenType.EXISTS

    METHOD IsIn() AS LOGIC
        RETURN LeadingToken != NULL .AND. LeadingToken:Type == XTokenType.IN

    METHOD IsQuantified() AS LOGIC
        RETURN LeadingToken != NULL .AND. ;
            (LeadingToken:Type == XTokenType.ANY .OR. LeadingToken:Type == XTokenType.SOME .OR. ;
             LeadingToken:Type == XTokenType.ALL)

    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:ValueExpression != NULL
            visitor(SELF:ValueExpression)
        ENDIF
        RETURN

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        IF ValueExpression != NULL
            RETURN ValueExpression:GetTableDependencies(tableAliases)
        ENDIF
        RETURN List<STRING>{}

    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SELF:RenderResolved(sb, NULL)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderResolved(sb, tableAliases)

    PRIVATE METHOD RenderResolved(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF SELF:IsIn()
            SELF:RenderMembershipPredicate(sb, tableAliases)
        ELSEIF SELF:IsExists()
            IF !IsPrepared
                THROW System.InvalidOperationException{"EXISTS subquery has not been prepared for execution"}
            ENDIF
            sb:Append(IIF(HasRows, ".T.", ".F."))
        ELSEIF SELF:IsScalar()
            IF !IsPrepared
                THROW System.InvalidOperationException{"Scalar subquery has not been prepared for execution"}
            ENDIF
            IF IsNil(Value) .OR. Value:IsNull
                sb:Append(".NULL.")
            ELSE
                SqlSubqueryExpressionContext.AppendValue(sb, Value)
            ENDIF
        ELSEIF SELF:IsQuantified()
            THROW System.InvalidOperationException{"Quantified subquery predicate must be evaluated as a WHERE predicate"}
        ELSE
            THROW System.InvalidOperationException{"Unknown subquery expression form"}
        ENDIF

    PRIVATE METHOD RenderMembershipPredicate(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF !IsPrepared .OR. Values == NULL
            THROW InvalidOperationException{"IN subquery has not been prepared for execution"}
        ENDIF
        IF Values:Count == 0
            sb:Append(IIF(IsNegated, ".T.", ".F."))
            RETURN
        ENDIF
        IF IsNegated
            sb:Append("(!")
        ENDIF
        sb:Append("INLIST(")
        SELF:AppendValueExpression(sb, tableAliases)
        sb:Append(", ")
        SELF:AppendValues(sb)
        sb:Append(")")
        IF IsNegated
            sb:Append(")")
        ENDIF

    PRIVATE METHOD AppendValueExpression(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF tableAliases == NULL
            ValueExpression:RenderString(sb)
        ELSE
            ValueExpression:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        RETURN

    PRIVATE METHOD AppendValues(sb AS StringBuilder) AS VOID
        LOCAL first := TRUE AS LOGIC
        FOREACH VAR value IN Values
            IF !first
                sb:Append(", ")
            ENDIF
            SqlSubqueryExpressionContext.AppendValue(sb, value)
            first := FALSE
        NEXT
        RETURN

    STATIC METHOD AppendValue(sb AS StringBuilder, value AS USUAL) AS VOID
        AppendLiteralValue(sb, value)
        RETURN
END CLASS

CLASS SqlInListExpressionContext INHERIT SqlExpressionContext
    PROPERTY ValueExpression AS SqlExpressionContext AUTO
    PROPERTY Items AS IList<SqlExpressionContext> AUTO
    PROPERTY IsNegated AS LOGIC AUTO
    CONSTRUCTOR()
        Items := List<SqlExpressionContext>{}
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:ValueExpression != NULL
            visitor(SELF:ValueExpression)
        ENDIF
        IF SELF:Items != NULL
            FOREACH VAR item IN SELF:Items
                IF item != NULL
                    visitor(item)
                ENDIF
            NEXT
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SELF:RenderResolved(sb, NULL)
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderResolved(sb, tableAliases)
    PRIVATE METHOD RenderResolved(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF IsNegated
            sb:Append("(!")
        ENDIF
        sb:Append("INLIST(")
        IF tableAliases == NULL
            ValueExpression:RenderString(sb)
        ELSE
            ValueExpression:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(", ")
        LOCAL first := TRUE AS LOGIC
        FOREACH VAR item IN Items
            IF !first
                sb:Append(", ")
            ENDIF
            IF tableAliases == NULL
                item:RenderString(sb)
            ELSE
                item:RenderStringWithFieldResolution(sb, tableAliases)
            ENDIF
            first := FALSE
        NEXT
        sb:Append(")")
        IF IsNegated
            sb:Append(")")
        ENDIF
    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        FOREACH VAR dep IN ValueExpression:GetTableDependencies(tableAliases)
            IF !result:Contains(dep)
                result:Add(dep)
            ENDIF
        NEXT
        FOREACH VAR item IN Items
            FOREACH VAR dep IN item:GetTableDependencies(tableAliases)
                IF !result:Contains(dep)
                    result:Add(dep)
                ENDIF
            NEXT
        NEXT
        RETURN result
END CLASS

END NAMESPACE
