// Context.prg
// Created by    : nikos
// Creation Date : 11/15/2025 11:05:07 PM
// Created for   :
// WorkStation   : DESKTOP-TJFSDLK

USING System.Collections.Generic
USING System.Text
using System.Diagnostics
using XSharp.RDD.Support
using XSharp.RDD.Enums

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
            SqlExpressionContext.RenderToken(sb, t)
        NEXT
END CLASS

/// A literal has a single token with known SQL value semantics. Simple
/// expressions are reserved for opaque macro-compiler input.
CLASS SqlLiteralExpressionContext INHERIT SqlExpressionContext
    PROPERTY Token AS XToken AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SqlExpressionContext.RenderToken(sb, Token)
END CLASS

/// A comparison-chain operator is syntax, not an opaque macro expression.
CLASS SqlOperatorExpressionContext INHERIT SqlExpressionContext
    PROPERTY Token AS XToken AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SqlExpressionContext.RenderToken(sb, Token)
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
                SqlExpressionContext.RenderToken(sb, token)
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
                IF FieldInTable(table, Name) != NIL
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
                IF FieldInTable(table, Name) != NIL
                    matchingTables:Add(table)
                ENDIF
            NEXT

            // Add all matching tables to dependencies
            result:AddRange(matchingTables)
        ENDIF
        RETURN result

    /// Helper method to check if a field exists in a table
    PRIVATE STATIC METHOD FieldInTable(tableName AS STRING, fieldName AS STRING) AS USUAL
        // If the table name matches the current workarea, check if the field exists
        IF Alias() == tableName
            RETURN FieldPos(fieldName) > 0
        ENDIF

        VAR area := RuntimeState.Workareas:FindAlias(tableName)
        IF area > 0
            // Return if the field exists
            VAR pos := (tableName)->FieldPos(fieldName)
            IF pos > 0
                RETURN (tableName)->DbStruct()[pos]
            ENDIF
        ENDIF

        RETURN NIL
END CLASS

/// Aggregate call represented in the expression tree so SELECT, HAVING, and
/// ORDER BY consumers can distinguish it from an ordinary scalar function.
CLASS SqlAggregateExpressionContext INHERIT SqlExpressionContext
    PROPERTY FunctionToken AS XToken AUTO
    PROPERTY Argument AS SqlExpressionContext AUTO
    PROPERTY IsStar AS LOGIC AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SqlExpressionContext.RenderToken(sb, FunctionToken)
        sb:Append("(")
        IF IsStar
            sb:Append("*")
        ELSEIF Argument != NULL
            Argument:RenderString(sb)
        ENDIF
        sb:Append(")")
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SqlExpressionContext.RenderToken(sb, FunctionToken)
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
        IF FunctionToken != NULL .AND. FunctionToken:Type == XTokenType.INLIST .AND. Exprs:Count >= 2
            IF FunctionToken != NULL
                sb:Append(FunctionToken:Leadingws)
            ENDIF
            SELF:RenderNullPropagatingInList(sb, tableAliases)
        ELSE
            SqlExpressionContext.RenderToken(sb, FunctionToken)
            sb:Append("(")
            FOR LOCAL argumentIndex := 0 AS INT TO Exprs:Count - 1
                IF argumentIndex > 0
                    sb:Append(", ")
                ENDIF
                SELF:AppendArgument(sb, argumentIndex, tableAliases)
            NEXT
            sb:Append(")")
        ENDIF

    PRIVATE METHOD AppendArgument(sb AS StringBuilder, argumentIndex AS INT, ;
        tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF tableAliases == NULL
            Exprs[argumentIndex]:RenderString(sb)
        ELSE
            Exprs[argumentIndex]:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF

    PRIVATE METHOD RenderNullPropagatingInList(sb AS StringBuilder, ;
        tableAliases AS IDictionary<STRING,STRING>) AS VOID
        // X#'s runtime INLIST returns LOGIC and cannot represent VFP's NULL
        // result. Preserve VFP's three-valued result around that call.
        sb:Append("IIF(ISNULL(")
        SELF:AppendArgument(sb, 0, tableAliases)
        sb:Append("), .NULL., IIF(")
        sb:Append(FunctionToken:Text)
        sb:Append("(")
        FOR LOCAL argumentIndex := 0 AS INT TO Exprs:Count - 1
            IF argumentIndex > 0
                sb:Append(", ")
            ENDIF
            SELF:AppendArgument(sb, argumentIndex, tableAliases)
        NEXT
        sb:Append("), .T., IIF(")
        FOR LOCAL argumentIndex := 1 AS INT TO Exprs:Count - 1
            IF argumentIndex > 1
                sb:Append(" .OR. ")
            ENDIF
            sb:Append("ISNULL(")
            SELF:AppendArgument(sb, argumentIndex, tableAliases)
            sb:Append(")")
        NEXT
        sb:Append(", .NULL., .F.)))")

END CLASS

CLASS SqlParenExpressionContext INHERIT SqlExpressionContext
    PROPERTY Open AS XToken AUTO
    PROPERTY Expr AS SqlExpressionContext AUTO
    PROPERTY Close AS XToken AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SqlExpressionContext.RenderToken(sb, Open)
        Expr:RenderString(sb)
        SqlExpressionContext.RenderToken(sb, Close)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SqlExpressionContext.RenderToken(sb, Open)
        Expr:RenderStringWithFieldResolution(sb, tableAliases)
        SqlExpressionContext.RenderToken(sb, Close)

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        RETURN Expr:GetTableDependencies(tableAliases)
END CLASS

CLASS SqlBinaryExpressionContext INHERIT SqlExpressionContext
    PROPERTY Left AS SqlExpressionContext AUTO
    PROPERTY Op AS XToken AUTO
    PROPERTY Right AS SqlExpressionContext AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        Left:RenderString(sb)
        SqlExpressionContext.RenderToken(sb, Op)
        Right:RenderString(sb)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        Left:RenderStringWithFieldResolution(sb, tableAliases)
        SqlExpressionContext.RenderToken(sb, Op)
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
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SqlExpressionContext.RenderToken(sb, Op)
        Expr:RenderString(sb)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SqlExpressionContext.RenderToken(sb, Op)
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

    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SELF:RenderNullPropagatingString(sb, NULL)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, ;
        tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderNullPropagatingString(sb, tableAliases)

    PRIVATE METHOD RenderNullPropagatingString(sb AS StringBuilder, ;
        tableAliases AS IDictionary<STRING,STRING>) AS VOID
        // Evaluate operands in an IIF expression so a NULL comparison remains
        // NULL in SELECT output instead of becoming a false logical value.
        sb:Append(SELF:GetLeadingWhitespace(Left))
        sb:Append("IIF(ISNULL(")
        IF tableAliases == NULL
            Left:RenderString(sb)
        ELSE
            Left:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(") .OR. ISNULL(")
        IF tableAliases == NULL
            Right:RenderString(sb)
        ELSE
            Right:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append("), .NULL., (")
        IF tableAliases == NULL
            Left:RenderString(sb)
        ELSE
            Left:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        SqlExpressionContext.RenderToken(sb, Op)
        IF tableAliases == NULL
            Right:RenderString(sb)
        ELSE
            Right:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append("))")

    PRIVATE METHOD GetLeadingWhitespace(expression AS SqlExpressionContext) AS STRING
        IF expression IS SqlSimpleExpressionContext VAR simpleExpression .AND. ;
           simpleExpression:Tokens != NULL .AND. simpleExpression:Tokens:Count > 0
            RETURN simpleExpression:Tokens[0]:Leadingws
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpression .AND. ;
               nameExpression:Tokens != NULL .AND. nameExpression:Tokens:Count > 0
            RETURN nameExpression:Tokens[0]:Leadingws
        ELSEIF expression IS SqlLiteralExpressionContext VAR literalExpression .AND. ;
               literalExpression:Token != NULL
            RETURN literalExpression:Token:Leadingws
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN parenExpression:Open:Leadingws
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN prefixExpression:Op:Leadingws
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN SELF:GetLeadingWhitespace(binaryExpression:Left)
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression .AND. ;
               aggregateExpression:FunctionToken != NULL
            RETURN aggregateExpression:FunctionToken:Leadingws
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionExpression .AND. ;
               functionExpression:FunctionToken != NULL
            RETURN functionExpression:FunctionToken:Leadingws
        ELSEIF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. ;
               subqueryExpression:LeadingToken != NULL
            RETURN subqueryExpression:LeadingToken:Leadingws
        ENDIF
        RETURN ""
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
        IF IsNegated .AND. SELF:HasNullValue()
            sb:Append(".F.")
            RETURN
        ENDIF
        IF !SELF:HasNonNullValue()
            sb:Append(".F.")
            RETURN
        ENDIF
        // WHERE treats UNKNOWN as nonmatching. Emit an explicit Boolean result so
        // MacroCompiler's NOT/.NULL. coercion cannot admit NULL outer values.
        sb:Append("IIF(ISNULL(")
        SELF:AppendValueExpression(sb, tableAliases)
        sb:Append("), .F., IIF(INLIST(")
        SELF:AppendValueExpression(sb, tableAliases)
        sb:Append(", ")
        SELF:AppendNonNullValues(sb)
        sb:Append("), ")
        sb:Append(IIF(IsNegated, ".F., .T.))", ".T., .F.))"))

    PRIVATE METHOD AppendValueExpression(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF tableAliases == NULL
            ValueExpression:RenderString(sb)
        ELSE
            ValueExpression:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        RETURN

    PRIVATE METHOD HasNullValue() AS LOGIC
        FOREACH VAR value IN Values
            IF value:IsNull
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE METHOD HasNonNullValue() AS LOGIC
        FOREACH VAR value IN Values
            IF !value:IsNull
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE METHOD AppendNonNullValues(sb AS StringBuilder) AS VOID
        LOCAL first := TRUE AS LOGIC
        FOREACH VAR value IN Values
            IF value:IsNull
                LOOP
            ENDIF
            IF !first
                sb:Append(", ")
            ENDIF
            SqlSubqueryExpressionContext.AppendValue(sb, value)
            first := FALSE
        NEXT
        RETURN

    STATIC METHOD AppendValue(sb AS StringBuilder, value AS USUAL) AS VOID
        IF value:IsNull
            sb:Append(".NULL.")
            RETURN
        ENDIF
        VAR boxed := (OBJECT)value
        SWITCH UsualType(boxed)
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
            IF UsualType(boxed) == __UsualType.Byte .OR. UsualType(boxed) == __UsualType.ShortInt .OR. ;
               UsualType(boxed) == __UsualType.Word .OR. UsualType(boxed) == __UsualType.Long .OR. ;
               UsualType(boxed) == __UsualType.DWord .OR. UsualType(boxed) == __UsualType.Int64 .OR. ;
               UsualType(boxed) == __UsualType.UInt64 .OR. UsualType(boxed) == __UsualType.Real4 .OR. ;
               UsualType(boxed) == __UsualType.Real8 .OR. UsualType(boxed) == __UsualType.Float .OR. ;
               UsualType(boxed) == __UsualType.Decimal .OR. ;
               UsualType(boxed) == __UsualType.Currency
                sb:Append(Convert.ToString(boxed, System.Globalization.CultureInfo.InvariantCulture))
            ELSE
                THROW Error{"Unsupported value type in subquery result"}
            ENDIF
        END SWITCH
END CLASS

CLASS SqlInListExpressionContext INHERIT SqlExpressionContext
    PROPERTY ValueExpression AS SqlExpressionContext AUTO
    PROPERTY Items AS IList<SqlExpressionContext> AUTO
    PROPERTY IsNegated AS LOGIC AUTO
    CONSTRUCTOR()
        Items := List<SqlExpressionContext>{}
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SELF:RenderResolved(sb, NULL)
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderResolved(sb, tableAliases)
    PRIVATE METHOD RenderResolved(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        sb:Append("(!ISNULL(")
        IF tableAliases == NULL
            ValueExpression:RenderString(sb)
        ELSE
            ValueExpression:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(") .AND. ")
        IF IsNegated
            sb:Append("!")
        ENDIF
        sb:Append("INLIST(")
        IF tableAliases == NULL
            ValueExpression:RenderString(sb)
        ELSE
            ValueExpression:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(", ")
        LOCAL first := TRUE AS LOGIC
        LOCAL containsNull := FALSE AS LOGIC
        FOREACH VAR item IN Items
            IF !first
                sb:Append(", ")
            ENDIF
            IF tableAliases == NULL
                item:RenderString(sb)
            ELSE
                item:RenderStringWithFieldResolution(sb, tableAliases)
            ENDIF
            IF item:ToString():Trim():Equals(".NULL.", StringComparison.OrdinalIgnoreCase)
                containsNull := TRUE
            ENDIF
            first := FALSE
        NEXT
        sb:Append(")")
        IF IsNegated .AND. containsNull
            sb:Append(" .AND. .F.")
        ENDIF
        sb:Append(")")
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
