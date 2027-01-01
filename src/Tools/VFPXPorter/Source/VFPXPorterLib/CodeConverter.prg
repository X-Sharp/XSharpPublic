// CodeConverter.prg
// Created by    : fabri
// Creation Date : 1/11/2021 2:06:32 PM
// Created for   :
// WorkStation   : FABPORTABLE


USING System
USING System.Collections.Generic
USING System.Text
USING System.IO
USING Newtonsoft.Json

BEGIN NAMESPACE VFPXPorterLib

	/// <summary>
	/// The CodeConverter class.
	/// Provide several methods to convert some VFP code to XSharp
	/// </summary>
	CLASS CodeConverter

		PRIVATE _keepOriginal AS LOGIC
		PRIVATE _convertThisObject AS LOGIC
		PRIVATE _convertStatement AS LOGIC
		PRIVATE _convertStatementOnlyIfLast AS LOGIC
		PRIVATE _expandWithEndWith AS LOGIC
		PRIVATE _expandElif AS LOGIC
		PRIVATE _disableFunctionIf AS LOGIC
		PRIVATE _expandAbbreviations AS LOGIC
		PRIVATE _hoistLocals AS LOGIC
		PRIVATE _prefixTypeNameFields AS LOGIC
		PRIVATE _lineContent AS SortedDictionary<INT,STRING>


		PROPERTY Statements AS List<STRING> AUTO

		PROPERTY VFPElements AS Dictionary<STRING,STRING> AUTO

		PROPERTY ColorProperties AS List<STRING> AUTO

		/// <summary>
		/// Cursor/alias names that collide with a resolvable .NET/X# type (e.g. "Currency").
		/// A leading "Name." is rewritten to "Name->" so the field is resolved as a DBF alias
		/// field instead of a static member of the colliding type. See AliasTypeCollisions.json.
		/// </summary>
		PROPERTY AliasTypeCollisions AS List<STRING> AUTO


		CONSTRUCTOR( ko AS LOGIC, cvtThisObject AS LOGIC, cvtStatement AS LOGIC, cvtOnlyIfLast AS LOGIC, expandWith := TRUE AS LOGIC, expandElif := TRUE AS LOGIC, disableFunctionIf := TRUE AS LOGIC, expandAbbreviations := TRUE AS LOGIC, hoistLocals := TRUE AS LOGIC, prefixTypeNameFields := TRUE AS LOGIC )
			SELF:_keepOriginal := ko
			SELF:_convertThisObject := cvtThisObject
			SELF:_convertStatement := cvtStatement
			SELF:_convertStatementOnlyIfLast := cvtOnlyIfLast
			SELF:_expandWithEndWith := expandWith
			SELF:_expandElif := expandElif
			SELF:_disableFunctionIf := disableFunctionIf
			SELF:_expandAbbreviations := expandAbbreviations
			SELF:_hoistLocals := hoistLocals
			SELF:_prefixTypeNameFields := prefixTypeNameFields
			// We will store the line Number where we need to add comments
			// These are sorted in Reverse Order ( Greatest -> Lowest )
			SELF:_lineContent := SortedDictionary<INT,STRING>{ ReverseInt{} }
			SELF:Statements := List<String>{}
			SELF:VFPElements := Dictionary<STRING,STRING>{}
			SELF:ColorProperties := List<STRING>{}
			SELF:AliasTypeCollisions := List<STRING>{}

			// The lines of source code that will handle that Code
		PROPERTY Source AS List<STRING> AUTO

		/// <summary>
		///
		/// </summary>
		/// <param name="cdeBlock"></param>
		PUBLIC METHOD ProcessEvent( cdeBlock AS EventCode ) AS VOID
			// LOCAL Name AS STRING
			// //
			// Name := ""
			SELF:Source := cdeBlock:Source
			// IF cdeBlock:Owner != NULL
				// Name := cdeBlock:Owner:Name
				// IF cdeBlock:Owner:Owner != NULL
					// IF cdeBlock:Owner:Owner:IsInLibrary
						// Name := ""
					// ENDIF
				// ENDIF
			// ENDIF
			SELF:_lineContent:Clear()
			//
			// VFP: the line after a comment ending with ";" is part of the comment
			CodeConverter.CommentContinuedComments( SELF:Source )
			IF SELF:_expandElif
				CodeConverter.ExpandElif( SELF:Source )
			ENDIF
			IF SELF:_disableFunctionIf
				CodeConverter.DisableFunctionIf( SELF:Source )
			ENDIF
			IF SELF:_expandAbbreviations
				CodeConverter.ExpandFunctionAbbreviations( SELF:Source, CodeConverter.VfpFunctions )
			ENDIF
			IF SELF:_expandWithEndWith
				SELF:ExpandWithEndWith()
			ENDIF
			SELF:NormalizeLegacyOperators()
			CodeConverter.ConvertMacroDateLiterals( SELF:Source )
			CodeConverter.ConvertEmptyDateLiterals( SELF:Source )
			IF SELF:_prefixTypeNameFields
				CodeConverter.PrefixTypeNameFields( SELF:Source, CodeConverter.FieldTypeNames )
			ENDIF
			IF SELF:_hoistLocals
				CodeConverter.HoistLocals( SELF:Source )
			ENDIF
			SELF:CommentExternalDeclarations()
			SELF:CommentDeclareStatements()
			SELF:ConvertDeclarationTypes()
			SELF:StripParameterMDot()
			SELF:QuoteIncludeDirectives()
			SELF:FixCommandMacroArgs()
			IF SELF:_convertStatement
				SELF:ChangeStatement()
			ENDIF
			SELF:ChangeColorProperties()
			// Suspended: side effects on generated code, kept for reference (2026-07-27)
			// SELF:ChangeAliasTypeCollisions()
			IF SELF:_convertThisObject
				IF cdeBlock:Owner != NULL
					SELF:ChangeThisObject( cdeBlock:Owner:FoxClassName )
				ENDIF
			ENDIF
			// Now, add the original line as Comment, just before the changed one
			IF SELF:_keepOriginal .AND. _lineContent:Count > 0
				FOREACH VAR lineInfo IN _lineContent
					SELF:Source:Insert( lineInfo:Key, "** VFPXPorter -=>" + lineInfo:Value)
				NEXT
			ENDIF
			//
			cdeBlock:Source := SELF:Source

		PUBLIC METHOD ProcessProcedure( sourceCode AS STRING, procedureName AS STRING ) AS VOID
			SELF:Source := ReadSource(sourceCode)
			SELF:CheckForProcedureName(procedureName)
			// VFP: the line after a comment ending with ";" is part of the comment
			CodeConverter.CommentContinuedComments( SELF:Source )
			IF SELF:_expandElif
				CodeConverter.ExpandElif( SELF:Source )
			ENDIF
			IF SELF:_disableFunctionIf
				CodeConverter.DisableFunctionIf( SELF:Source )
			ENDIF
			IF SELF:_expandAbbreviations
				CodeConverter.ExpandFunctionAbbreviations( SELF:Source, CodeConverter.VfpFunctions )
			ENDIF
			IF SELF:_expandWithEndWith
				SELF:ExpandWithEndWith()
			ENDIF
			SELF:NormalizeLegacyOperators()
			CodeConverter.ConvertMacroDateLiterals( SELF:Source )
			CodeConverter.ConvertEmptyDateLiterals( SELF:Source )
			IF SELF:_prefixTypeNameFields
				CodeConverter.PrefixTypeNameFields( SELF:Source, CodeConverter.FieldTypeNames )
			ENDIF
			IF SELF:_hoistLocals
				CodeConverter.HoistLocals( SELF:Source )
			ENDIF
			SELF:CommentExternalDeclarations()
			SELF:CommentDeclareStatements()
			SELF:ConvertDeclarationTypes()
			SELF:StripParameterMDot()
			SELF:QuoteIncludeDirectives()
			SELF:FixCommandMacroArgs()
			IF SELF:_convertStatement
				SELF:ChangeStatement()
			ENDIF
			SELF:ChangeColorProperties()
			// Suspended: side effects on generated code, kept for reference (2026-07-27)
			// SELF:ChangeAliasTypeCollisions()

		// Converts a block of menu handler code: applies statement→method-call conversions
		// and VFPElements substitutions (THISFORM./THISFORMSET.) without the form-perspective
		// logic that ProcessEvent uses. Caller sets Source on return.
		PUBLIC METHOD ProcessMenuCode( sourceCode AS STRING ) AS VOID
			SELF:Source := ReadSource(sourceCode)
			// VFP: the line after a comment ending with ";" is part of the comment
			CodeConverter.CommentContinuedComments( SELF:Source )
			IF SELF:_expandElif
				CodeConverter.ExpandElif( SELF:Source )
			ENDIF
			IF SELF:_disableFunctionIf
				CodeConverter.DisableFunctionIf( SELF:Source )
			ENDIF
			IF SELF:_expandAbbreviations
				CodeConverter.ExpandFunctionAbbreviations( SELF:Source, CodeConverter.VfpFunctions )
			ENDIF
			IF SELF:_expandWithEndWith
				SELF:ExpandWithEndWith()
			ENDIF
			SELF:NormalizeLegacyOperators()
			CodeConverter.ConvertMacroDateLiterals( SELF:Source )
			CodeConverter.ConvertEmptyDateLiterals( SELF:Source )
			IF SELF:_prefixTypeNameFields
				CodeConverter.PrefixTypeNameFields( SELF:Source, CodeConverter.FieldTypeNames )
			ENDIF
			IF SELF:_hoistLocals
				CodeConverter.HoistLocals( SELF:Source )
			ENDIF
			SELF:CommentExternalDeclarations()
			SELF:CommentDeclareStatements()
			SELF:ConvertDeclarationTypes()
			SELF:StripParameterMDot()
			SELF:QuoteIncludeDirectives()
			SELF:FixCommandMacroArgs()
			IF SELF:_convertStatement
				SELF:ChangeStatement()
			ENDIF
			SELF:ChangeColorProperties()
			// Suspended: side effects on generated code, kept for reference (2026-07-27)
			// SELF:ChangeAliasTypeCollisions()
			IF SELF:_convertThisObject
				SELF:ChangeThisObject()
			ENDIF



		// Expands WITH...ENDWITH blocks: replaces leading-dot member references with the
		// fully qualified object path from the WITH expression. Handles nested WITH blocks
		// by maintaining a stack of object prefixes. The WITH/ENDWITH lines themselves are
		// commented out but preserved for readability.
		PRIVATE METHOD ExpandWithEndWith() AS VOID
			VAR withStack := Stack<STRING>{}
			FOR VAR i := 0 TO SELF:Source:Count - 1
				VAR line := SELF:Source[i]
				VAR trimmed := line:TrimStart()
				VAR indent := line:Substring(0, line:Length - trimmed:Length)
				IF trimmed:StartsWith("*") .OR. trimmed:StartsWith("&&") .OR. trimmed:StartsWith("//")
					LOOP
				ENDIF
				VAR upper := trimmed:ToUpperInvariant()
				IF StartsWithKeyword(upper, "WITH")
					IF upper:Length > 4
						VAR originalExpr := trimmed:Substring(4):TrimStart()
						VAR resolvedExpr := originalExpr
						IF resolvedExpr:StartsWith(".") .AND. withStack:Count > 0
							resolvedExpr := withStack:Peek() + resolvedExpr
						ENDIF
						withStack:Push(resolvedExpr)
						SELF:Source[i] := indent + "// WITH " + originalExpr
					ENDIF
					LOOP
				ENDIF
				IF upper == "ENDWITH" .OR. StartsWithKeyword(upper, "ENDWITH") .OR. ;
				   upper == "END WITH" .OR. StartsWithKeyword(upper, "END WITH")
					IF withStack:Count > 0
						SELF:Source[i] := indent + "// " + trimmed
						withStack:Pop()
					ENDIF
					LOOP
				ENDIF
				IF withStack:Count > 0
					SELF:Source[i] := SELF:RewriteWithShorthand( line, withStack:Peek() )
				ENDIF
			NEXT

			// Rewrites every standalone leading-dot member reference in line (e.g. ".oTool"
			// inside "IF !ISNULL(.oTool)") to prefix + ".oTool", not just ones at the very
			// start of the line. String literals and && comments are left untouched, and
			// decimal literals (".5"), chained member access ("obj.Member"), and VFP logical
			// literals/operators (.T. .F. .AND. .OR. .NOT. .NULL.) are recognized and skipped.
			PRIVATE METHOD RewriteWithShorthand( line AS STRING, prefix AS STRING ) AS STRING
				LOCAL quoteChar := (CHAR)0 AS CHAR
				LOCAL sb := StringBuilder{ line:Length } AS StringBuilder
				LOCAL i := 0 AS INT
				DO WHILE i < line:Length
					LOCAL c := line[i] AS CHAR
					IF quoteChar != (CHAR)0
						sb:Append(c)
						IF c == quoteChar
							quoteChar := (CHAR)0
						ENDIF
						i++
						LOOP
					ENDIF
					IF c == '"' .OR. (INT)c == 39 .OR. c == '['
						quoteChar := IIF( c == '[', ']', c )
						sb:Append(c)
						i++
						LOOP
					ENDIF
					// Rest of line is a && comment: copy verbatim and stop scanning.
					IF c == '&' .AND. i+1 < line:Length .AND. line[i+1] == '&'
						sb:Append( line:Substring(i) )
						EXIT
					ENDIF
					IF c == '.' .AND. SELF:IsWithShorthandDot( line, i )
						sb:Append( prefix )
					ENDIF
					sb:Append(c)
					i++
				ENDDO
				RETURN sb:ToString()

			// Returns TRUE if the '.' at position pos in line begins a VFP WITH-shorthand
			// member reference (e.g. ".Property"), rather than a decimal literal (".5"),
			// a chained member access ("obj.Member"), or a logical literal/operator
			// (".T." / ".F." / ".AND." / ".OR." / ".NOT." / ".NULL.").
			PRIVATE METHOD IsWithShorthandDot( line AS STRING, pos AS INT ) AS LOGIC
				// Must not be a continuation of an identifier or a closing grouping token.
				IF pos > 0
					LOCAL prevC := line[pos-1] AS CHAR
					IF Char.IsLetterOrDigit(prevC) .OR. prevC == '_' .OR. prevC == ')' .OR. prevC == ']'
						RETURN FALSE
					ENDIF
				ENDIF
				// Must be followed by an identifier-start character (a digit here means a
				// decimal literal like ".5", not a member reference).
				IF pos+1 >= line:Length .OR. !( Char.IsLetter(line[pos+1]) .OR. line[pos+1] == '_' )
					RETURN FALSE
				ENDIF
				LOCAL j := pos + 1 AS INT
				DO WHILE j < line:Length .AND. ( Char.IsLetterOrDigit(line[j]) .OR. line[j] == '_' )
					j++
				ENDDO
				IF j < line:Length .AND. line[j] == '.'
					LOCAL rawToken := line:Substring(pos+1, j-pos-1) AS STRING
					LOCAL upperToken := rawToken:ToUpperInvariant() AS STRING
					IF upperToken == "T" .OR. upperToken == "F" .OR. upperToken == "AND" .OR. ;
					   upperToken == "OR" .OR. upperToken == "NOT" .OR. upperToken == "NULL"
						RETURN FALSE
					ENDIF
				ENDIF
				RETURN TRUE

			// We will enumerate the lines of source code
			// and change the "perspective" : FoxPro handler is from the Control perspective; .NET are from the Form perspective
			// -> change this. to thisObject.
			// The VAR thisObject is injected during export
		PRIVATE METHOD ChangeThisObject( FoxClassName := "" AS STRING ) AS VOID
			LOCAL line AS STRING
			LOCAL startLine := 0 AS INT
			LOCAL toBeContinued := FALSE AS LOGIC
			// First, process Parent Call
			FOR VAR i := 0 TO SELF:Source:Count-1
				line := SELF:Source[i]
				// TODO : Try to do this only once...will be three times faster...
				IF SELF:_keepOriginal
					IF line:TrimEnd():EndsWith(";")
						toBeContinued := TRUE
					ELSE
						IF toBeContinued
							toBeContinued := FALSE
						ELSE
							startLine := i
						ENDIF
					ENDIF
				ENDIF
				// Change this. to thisObject.
				//line := SELF:SearchAndReplace( startLine, line, "this.", "thisObject.", null )
				// Change Parent. to _Parent.
				//line := SELF:SearchAndReplace( startLine, line, "Parent.", "_Parent.", null )
				// Change VFP Elts To WinForms Elts
				FOREACH VAR elt IN SELF:VFPElements
					line := SELF:SearchAndReplace( startLine, line, elt:Key, elt:Value, null )
				NEXT
				//
				SELF:Source[i] := line
			NEXT
			RETURN
		END METHOD

		// Converts  CMD &var[suffix] [rest]  →  CMD (var + e"\\suffix") [rest]
		// so the expression-form #command rules in VFPCmd.xh can match at compile time.
		// Handles: DO FORM, USE, and plain DO (not DO WHILE / DO CASE / DO EVENTS / DO WITH).
		PRIVATE METHOD FixCommandMacroArgs() AS VOID
			FOR VAR i := 0 TO SELF:Source:Count - 1
				VAR converted := SELF:TryConvertMacroCommand(SELF:Source[i])
				IF converted == NULL
					converted := SELF:TryConvertOnSelectionMacro(SELF:Source[i])
				ENDIF
				IF converted != NULL
					SELF:Source[i] := converted
				ENDIF
			NEXT

		// Returns the converted line if it matches CMD &var[suffix], or NULL if the line does not apply.
		PRIVATE METHOD TryConvertMacroCommand(line AS STRING) AS STRING

			// --- 1. Skip leading whitespace ---
			VAR pos := 0
			WHILE pos < line:Length .AND. Char.IsWhiteSpace(line[pos])
				pos++
			END WHILE
			IF pos >= line:Length
				RETURN NULL
			ENDIF

			// --- 2. Match command keyword ---
			VAR tail   := line:Substring(pos)   // line from first non-space character
			VAR cmdLen := 0
			IF StartsWithKeyword(tail, "DO FORM")
				cmdLen := 7
			ELSEIF StartsWithKeyword(tail, "REPORT FORM")
				// REPORT FORM &var\suffix.frx — the macro+suffix is not parseable by the X# preprocessor
				// as a single token, so we rewrite it to REPORT FORM (var + e"\\suffix.frx") here,
				// which the expression-form #command rules in VFPCmd.xh can then match via (<ReportExpr>).
				cmdLen := 11
			ELSEIF StartsWithKeyword(tail, "USE")
				cmdLen := 3
			ELSEIF StartsWithKeyword(tail, "DO")
				// Plain DO — reject if followed by a keyword that starts a structured statement
				VAR afterDo := tail:Substring(2):TrimStart()
				IF StartsWithKeyword(afterDo, "FORM")   .OR. StartsWithKeyword(afterDo, "WHILE")  .OR. ;
				   StartsWithKeyword(afterDo, "CASE")   .OR. StartsWithKeyword(afterDo, "EVENTS") .OR. ;
				   StartsWithKeyword(afterDo, "WITH")
					RETURN NULL
				ENDIF
				cmdLen := 2
			ELSE
				RETURN NULL
			ENDIF

			// --- 3. Skip whitespace between keyword and argument ---
			pos += cmdLen
			WHILE pos < line:Length .AND. Char.IsWhiteSpace(line[pos])
				pos++
			END WHILE

			// --- 4. Must be followed by '&' (VFP macro operator) ---
			IF pos >= line:Length .OR. line[pos] != '&'
				RETURN NULL
			ENDIF
			VAR amperPos := pos
			pos++   // skip '&'

			// --- 5. Variable name: starts with letter or '_', then letters / digits / '_' ---
			IF pos >= line:Length .OR. (!Char.IsLetter(line[pos]) .AND. line[pos] != '_')
				RETURN NULL
			ENDIF
			VAR varStart := pos
			WHILE pos < line:Length .AND. (Char.IsLetterOrDigit(line[pos]) .OR. line[pos] == '_')
				pos++
			END WHILE
			VAR varname := line:Substring(varStart, pos - varStart)

			// --- 6. Suffix: non-whitespace characters after the variable name (e.g. "\find", ".dbf") ---
			VAR suffixStart := pos
			WHILE pos < line:Length .AND. !Char.IsWhiteSpace(line[pos])
				pos++
			END WHILE
			VAR suffix := line:Substring(suffixStart, pos - suffixStart)

			// --- 7. Build replacement ---
			VAR prefix := line:Substring(0, amperPos)   // indent + command + space (everything before '&')
			VAR rest   := line:Substring(pos)            // remainder: " WITH ..." or ""
			VAR q      := e"\""
			IF String.IsNullOrEmpty(suffix)
				RETURN prefix + "(" + varname + ")" + rest
			ELSE
				// Double backslashes so the e"..." string literal is correct in all X# dialects
				VAR escaped := suffix:Replace("\", "\\")
				RETURN prefix + "(" + varname + " + e" + q + escaped + q + ")" + rest
			ENDIF

		// Rewrites  ON SELECTION BAR/PAD/POPUP ... DO &var[suffix] [rest]
		//       →   ON SELECTION BAR/PAD/POPUP ... DO (var + e"\\suffix") [rest]
		// so the DO (<ExprName>) rules in VFPXMenu.xh can match at compile time.
		// Returns the rewritten line, or NULL if the line does not match.
		PRIVATE METHOD TryConvertOnSelectionMacro(line AS STRING) AS STRING
			// Fast check: line must start with ON (after optional whitespace)
			VAR trimmed := line:TrimStart()
			IF !StartsWithKeyword(trimmed, "ON SELECTION")
				RETURN NULL
			ENDIF
			VAR upper := line:ToUpperInvariant()
			// Scan for the pattern: whitespace + "DO" + whitespace + '&'
			VAR ampAt := -1
			VAR i     := 0
			WHILE i < upper:Length - 3
				IF Char.IsWhiteSpace(upper[i])          .AND. ;
				   upper[i+1] == 'D'                    .AND. ;
				   upper[i+2] == 'O'                    .AND. ;
				   Char.IsWhiteSpace(upper[i+3])
					// Found " DO " — also skip optional "FORM " keyword, then look for '&'
					VAR j := i + 4
					WHILE j < upper:Length .AND. Char.IsWhiteSpace(upper[j])
						j++
					END WHILE
					// Handle "DO FORM &var" as well as "DO &var"
					IF j + 4 < upper:Length .AND. StartsWithKeyword(upper:Substring(j), "FORM")
						j += 4
						WHILE j < upper:Length .AND. Char.IsWhiteSpace(upper[j])
							j++
						END WHILE
					ENDIF
					IF j < upper:Length .AND. line[j] == '&'
						ampAt := j
						EXIT
					ENDIF
				ENDIF
				i++
			END WHILE
			IF ampAt < 0
				RETURN NULL
			ENDIF
			// Extract variable name after '&'
			VAR varStart := ampAt + 1
			IF varStart >= line:Length .OR. ;
			   (!Char.IsLetter(line[varStart]) .AND. line[varStart] != '_')
				RETURN NULL
			ENDIF
			VAR p := varStart
			WHILE p < line:Length .AND. (Char.IsLetterOrDigit(line[p]) .OR. line[p] == '_')
				p++
			END WHILE
			VAR varname := line:Substring(varStart, p - varStart)
			// Extract suffix: non-whitespace characters following the variable name
			VAR suffixStart := p
			WHILE p < line:Length .AND. !Char.IsWhiteSpace(line[p])
				p++
			END WHILE
			VAR suffix := line:Substring(suffixStart, p - suffixStart)
			// Rebuild: everything before '&' + (var [+ e"\\suffix"]) + rest
			VAR beforeAmp := line:Substring(0, ampAt)
			VAR rest      := line:Substring(p)
			VAR q         := e"\""
			IF String.IsNullOrEmpty(suffix)
				RETURN beforeAmp + "(" + varname + ")" + rest
			ELSE
				VAR escaped := suffix:Replace("\", "\\")
				RETURN beforeAmp + "(" + varname + " + e" + q + escaped + q + ")" + rest
			ENDIF

		/// <summary>
		/// Rewrites the VFP #ELIF directive, which X# does not support, as #ELSE followed by a nested #IF:
		/// "#IF a / #ELIF b / #ELSE / #ENDIF" becomes "#IF a / #ELSE / #IF b / #ELSE / #ENDIF / #ENDIF".
		/// Each #ELIF opens one more #IF, so the #ENDIF of the block is repeated once per #ELIF.
		/// An #ELIF without an open #IF is left as it is.
		/// </summary>
		/// <returns>TRUE when at least one #ELIF was rewritten.</returns>
		PUBLIC STATIC METHOD ExpandElif( lines AS IList<STRING> ) AS LOGIC
			// One entry per open #IF/#IFDEF/#IFNDEF: the number of #ELIF found in it
			VAR openIfs := Stack<INT>{}
			LOCAL changed := FALSE AS LOGIC
			LOCAL i := 0 AS INT
			DO WHILE i < lines:Count
				VAR line := lines[i]
				VAR text := IIF( line == NULL, "", line:TrimStart() )
				VAR indent := IIF( line == NULL, "", line:Substring( 0, line:Length - text:Length ) )
				IF text:StartsWith( "#" )
					// VFP accepts blanks between # and the directive name
					VAR directive := "#" + text:Substring( 1 ):TrimStart()
					IF StartsWithKeyword( directive, "#IF" ) .OR. StartsWithKeyword( directive, "#IFDEF" ) .OR. StartsWithKeyword( directive, "#IFNDEF" )
						openIfs:Push( 0 )
					ELSEIF StartsWithKeyword( directive, "#ELIF" ) .AND. openIfs:Count > 0
						VAR lower := directive:StartsWith( "#elif" )
						VAR condition := directive:Substring( 5 )
						lines[i] := indent + IIF( lower, "#else", "#ELSE" )
						i++
						lines:Insert( i, indent + IIF( lower, "#if", "#IF" ) + condition )
						openIfs:Push( openIfs:Pop() + 1 )
						changed := TRUE
					ELSEIF StartsWithKeyword( directive, "#ENDIF" ) .AND. openIfs:Count > 0
						VAR extra := openIfs:Pop()
						VAR endifText := directive:Substring( 0, 6 )
						FOR VAR j := 1 TO extra
							i++
							lines:Insert( i, indent + endifText )
						NEXT
					ENDIF
				ENDIF
				i++
			ENDDO
			RETURN changed

		/// <summary>
		/// TRUE when a VFP source line continues on the next line: it ends with ';', possibly followed by
		/// an inline "&&" comment and blanks (e.g. "	tnSize ;   && size in points").
		/// </summary>
		PUBLIC STATIC METHOD IsContinuedLine( line AS STRING ) AS LOGIC
			IF String.IsNullOrEmpty( line )
				RETURN FALSE
			ENDIF
			VAR code := line
			// Remove an inline comment, unless "&&" is inside a string
			LOCAL quote := '\0' AS CHAR
			FOR VAR i := 0 TO line:Length - 2
				VAR c := line[i]
				IF quote != '\0'
					IF c == quote
						quote := '\0'
					ENDIF
				ELSEIF c == '"' .OR. c == '\'' .OR. c == '['
					quote := IIF( c == '[', ']', c )
				ELSEIF c == '&' .AND. line[i+1] == '&'
					code := line:Substring( 0, i )
					EXIT
				ENDIF
			NEXT
			RETURN code:TrimEnd():EndsWith( ";" )

		// Returns TRUE when 'text' starts with 'keyword' (case-insensitive) at a word boundary,
		// i.e. the character after the keyword is not a letter, digit, or underscore.
		/// <summary>
		/// VFP evaluates #IF conditions when compiling, including function calls such as #IF "4" $ OS();
		/// the X# preprocessor only knows defines and literals. Such a #IF becomes #IF .F. (as VFP 9 does with
		/// this OS() test on current Windows), with the original condition in a comment, and a warning is logged.
		/// </summary>
		/// <returns>The number of #IF lines that were changed.</returns>
		PUBLIC STATIC METHOD DisableFunctionIf( lines AS IList<STRING> ) AS INT
			LOCAL changed := 0 AS INT
			FOR VAR i := 0 TO lines:Count - 1
				VAR line := lines[i]
				VAR text := IIF( line == NULL, "", line:TrimStart() )
				IF ! text:StartsWith( "#" )
					LOOP
				ENDIF
				VAR directive := "#" + text:Substring( 1 ):TrimStart()
				IF ! StartsWithKeyword( directive, "#IF" )
					LOOP
				ENDIF
				VAR condition := directive:Substring( 3 )
				// a name followed by "(", outside the string literals (AND, OR and NOT are operators)
				VAR withoutStrings := System.Text.RegularExpressions.Regex.Replace( condition, e"\"[^\"]*\"|'[^']*'", "" )
				IF System.Text.RegularExpressions.Regex.IsMatch( withoutStrings, "\b(?!(?:AND|OR|NOT)\b)[A-Za-z_][A-Za-z0-9_]*\s*\(", System.Text.RegularExpressions.RegexOptions.IgnoreCase )
					VAR indent := line:Substring( 0, line:Length - text:Length )
					VAR keyword := directive:Substring( 0, 3 )
					lines[i] := indent + keyword + " .F.  // VFPXPorter: was " + text:TrimEnd()
					XPorterLogger.Instance:Warning( "#IF with a function call (X# cannot evaluate it) changed to #IF .F.: " + text:Trim() )
					changed++
				ENDIF
			NEXT
			RETURN changed

		/// <summary>
		/// VFP expands the macros of a line before compiling it, so a date or datetime literal can be built from
		/// macros: {^&amp;lcYear./&amp;lcMonth./&amp;lcDay.}. X# cannot compile a macro inside a literal: the literal becomes
		/// EVALUATE("{^" + lcYear + "/" + lcMonth + "/" + lcDay + "}"), the same text evaluated when the line runs.
		/// Only &amp;name and &amp;name. macros are handled; strings and comments are left as they are.
		/// </summary>
		/// <returns>The number of literals that were changed.</returns>
		PUBLIC STATIC METHOD ConvertMacroDateLiterals( lines AS IList<STRING> ) AS INT
			LOCAL changed := 0 AS INT
			FOR VAR i := 0 TO lines:Count - 1
				VAR line := lines[i]
				IF String.IsNullOrEmpty( line ) .OR. line:IndexOf( "{^" ) < 0 .OR. line:IndexOf( '&' ) < 0
					LOOP
				ENDIF
				VAR trimmed := line:TrimStart()
				IF trimmed:StartsWith( "*" ) .OR. trimmed:StartsWith( "&&" ) .OR. trimmed:StartsWith( "//" )
					LOOP
				ENDIF
				VAR sb := StringBuilder{ line:Length + 32 }
				LOCAL quote := (CHAR) 0 AS CHAR
				LOCAL prev := (CHAR) 0 AS CHAR
				LOCAL pos := 0 AS INT
				DO WHILE pos < line:Length
					VAR c := line[pos]
					IF quote != (CHAR) 0
						sb:Append( c )
						IF c == quote
							quote := (CHAR) 0
							prev := c
						ENDIF
						pos++
						LOOP
					ENDIF
					IF c == '"' .OR. (INT) c == 39 .OR. ( c == '[' .AND. ! ( Char.IsLetterOrDigit( prev ) .OR. prev == '_' .OR. prev == ')' .OR. prev == ']' ) )
						quote := IIF( c == '[', ']', c )
						sb:Append( c )
						pos++
						LOOP
					ENDIF
					IF c == '&' .AND. pos + 1 < line:Length .AND. line[pos + 1] == '&'
						sb:Append( line:Substring( pos ) )
						EXIT
					ENDIF
					IF c == '{' .AND. pos + 1 < line:Length .AND. line[pos + 1] == '^'
						VAR close := line:IndexOf( '}', pos )
						IF close > pos
							VAR literal := line:Substring( pos, close - pos + 1 )
							VAR expression := MacroDateLiteralToEvaluate( literal )
							IF expression != NULL
								sb:Append( expression )
								XPorterLogger.Instance:Information( "Date literal with macros " + literal + " changed to " + expression )
								changed++
								pos := close + 1
								prev := ')'
								LOOP
							ENDIF
						ENDIF
					ENDIF
					sb:Append( c )
					IF c != ' ' .AND. c != '\t'
						prev := c
					ENDIF
					pos++
				ENDDO
				lines[i] := sb:ToString()
			NEXT
			RETURN changed

		/// <summary>
		/// {^&amp;a./&amp;b.} -> EVALUATE("{^" + a + "/" + b + "}"); NULL when the literal has no macro, or a macro
		/// that is not a plain name.
		/// </summary>
		PRIVATE STATIC METHOD MacroDateLiteralToEvaluate( literal AS STRING ) AS STRING
			IF literal:IndexOf( '&' ) < 0
				RETURN NULL
			ENDIF
			VAR parts := List<STRING>{}
			VAR text := StringBuilder{}
			LOCAL i := 0 AS INT
			DO WHILE i < literal:Length
				VAR c := literal[i]
				IF c == '&'
					VAR start := i + 1
					VAR j := start
					DO WHILE j < literal:Length .AND. ( Char.IsLetterOrDigit( literal[j] ) .OR. literal[j] == '_' )
						j++
					ENDDO
					IF j == start .OR. ! ( Char.IsLetter( literal[start] ) .OR. literal[start] == '_' )
						RETURN NULL     // &(expr) or a lone &: not handled
					ENDIF
					IF text:Length > 0
						parts:Add( e"\"" + text:ToString() + e"\"" )
						text:Clear()
					ENDIF
					parts:Add( literal:Substring( start, j - start ) )
					// the dot that ends the macro name
					IF j < literal:Length .AND. literal[j] == '.'
						j++
					ENDIF
					i := j
					LOOP
				ENDIF
				IF c == '"'
					RETURN NULL
				ENDIF
				text:Append( c )
				i++
			ENDDO
			IF text:Length > 0
				parts:Add( e"\"" + text:ToString() + e"\"" )
			ENDIF
			RETURN "EVALUATE(" + String.Join( " + ", parts ) + ")"

		PRIVATE STATIC _vfpFunctions AS List<STRING>
		/// <summary>
		/// The names of the VFP functions (Data\VFPFunctions.json), read once. Used to expand abbreviated function names.
		/// </summary>
		PUBLIC STATIC PROPERTY VfpFunctions AS List<STRING>
			GET
				IF _vfpFunctions == NULL
					TRY
						_vfpFunctions := JsonConvert.DeserializeObject<List<STRING>>( File.ReadAllText( XPorterSettings.VfpFunctionsFile ) )
					CATCH e AS Exception
						XPorterLogger.Instance:Error( "Cannot read " + XPorterSettings.VfpFunctionsFile + ": " + e:Message )
						_vfpFunctions := List<STRING>{}
					END TRY
				ENDIF
				RETURN _vfpFunctions
			END GET
			SET
				_vfpFunctions := VALUE
			END SET
		END PROPERTY

		/// <summary>
		/// VFP accepts any abbreviation of 4 letters or more of its function names: TRANS() for TRANSFORM(),
		/// EVAL() for EVALUATE(). X# needs the full name (and its own Eval() evaluates a codeblock, not a string).
		/// A call whose name is the start of exactly one VFP function is changed to that function. Strings, comments,
		/// TEXT..ENDTEXT blocks, \ lines, method calls (x.Name(), x:Name()), macros, and the functions, procedures and
		/// DECLAREd DLL functions of the same code are left as they are. When several VFP functions start with the
		/// name (CURSOR( in CREATE CURSOR), the call is left as it is.
		/// </summary>
		/// <param name="lines">The source code, changed in place.</param>
		/// <param name="functions">The names of the VFP functions.</param>
		/// <returns>The number of calls that were changed.</returns>
		PUBLIC STATIC METHOD ExpandFunctionAbbreviations( lines AS IList<STRING>, functions AS IList<STRING> ) AS INT
			IF lines == NULL .OR. functions == NULL .OR. functions:Count == 0
				RETURN 0
			ENDIF
			VAR known := HashSet<STRING>{ functions, StringComparer.OrdinalIgnoreCase }
			// The functions and procedures of this code win over the VFP functions
			VAR defined := HashSet<STRING>{ StringComparer.OrdinalIgnoreCase }
			VAR defRegex := System.Text.RegularExpressions.Regex{ "^\s*(?:(?:PROTECTED|HIDDEN|PUBLIC|STATIC)\s+)*(?:FUNCTION|FUNC|PROCEDURE|PROC)\s+([A-Za-z_][A-Za-z0-9_]*)", System.Text.RegularExpressions.RegexOptions.IgnoreCase }
			VAR declRegex := System.Text.RegularExpressions.Regex{ "^\s*DECLARE\s+(?:[A-Za-z]+\s+)?([A-Za-z_][A-Za-z0-9_]*)\s+IN\s+\S+(?:\s+AS\s+([A-Za-z_][A-Za-z0-9_]*))?", System.Text.RegularExpressions.RegexOptions.IgnoreCase }
			FOREACH VAR line IN lines
				IF line != NULL
					VAR m := defRegex:Match( line )
					IF m:Success
						defined:Add( m:Groups[1]:Value )
					ENDIF
					m := declRegex:Match( line )
					IF m:Success
						defined:Add( m:Groups[1]:Value )
						IF m:Groups[2]:Success
							defined:Add( m:Groups[2]:Value )
						ENDIF
					ENDIF
				ENDIF
			NEXT
			LOCAL changed := 0 AS INT
			LOCAL inText := FALSE AS LOGIC
			FOR VAR i := 0 TO lines:Count - 1
				VAR line := lines[i]
				IF String.IsNullOrEmpty( line )
					LOOP
				ENDIF
				VAR trimmed := line:TrimStart()
				IF inText
					IF StartsWithKeyword( trimmed, "ENDTEXT" )
						inText := FALSE
					ENDIF
					LOOP
				ENDIF
				IF StartsWithKeyword( trimmed, "TEXT" )
					inText := TRUE
					LOOP
				ENDIF
				IF trimmed:StartsWith( "*" ) .OR. trimmed:StartsWith( "&&" ) .OR. trimmed:StartsWith( "\" ) .OR. trimmed:StartsWith( "//" ) .OR. StartsWithKeyword( trimmed, "NOTE" )
					LOOP
				ENDIF
				lines[i] := ExpandAbbreviationsInLine( line, known, defined, REF changed )
			NEXT
			RETURN changed

		PRIVATE STATIC METHOD ExpandAbbreviationsInLine( line AS STRING, known AS HashSet<STRING>, defined AS HashSet<STRING>, changed REF INT ) AS STRING
			VAR sb := StringBuilder{ line:Length + 16 }
			LOCAL quote := (CHAR) 0 AS CHAR
			// The last character before the current position, blanks excluded
			LOCAL prev := (CHAR) 0 AS CHAR
			LOCAL i := 0 AS INT
			DO WHILE i < line:Length
				VAR c := line[i]
				IF quote != (CHAR) 0
					sb:Append( c )
					IF c == quote
						quote := (CHAR) 0
						prev := c
					ENDIF
					i++
					LOOP
				ENDIF
				// [ starts a string, except after a name, ) or ] where it is an array index
				IF c == '"' .OR. (INT) c == 39 .OR. ( c == '[' .AND. ! ( Char.IsLetterOrDigit( prev ) .OR. prev == '_' .OR. prev == ')' .OR. prev == ']' ) )
					quote := IIF( c == '[', ']', c )
					sb:Append( c )
					i++
					LOOP
				ENDIF
				// The rest of the line is a && comment
				IF c == '&' .AND. i + 1 < line:Length .AND. line[i + 1] == '&'
					sb:Append( line:Substring( i ) )
					EXIT
				ENDIF
				IF Char.IsLetter( c ) .OR. c == '_'
					VAR start := i
					DO WHILE i < line:Length .AND. ( Char.IsLetterOrDigit( line[i] ) .OR. line[i] == '_' )
						i++
					ENDDO
					VAR name := line:Substring( start, i - start )
					VAR j := i
					DO WHILE j < line:Length .AND. ( line[j] == ' ' .OR. line[j] == '\t' )
						j++
					ENDDO
					VAR replacement := name
					// A function call: not a method (x.Name(, x:Name(, alias->Name() and not a macro (&Name()
					IF j < line:Length .AND. line[j] == '(' .AND. prev != '.' .AND. prev != ':' .AND. prev != '>' .AND. prev != '&'
						replacement := ExpandAbbreviation( name, known, defined )
						IF replacement != name
							changed++
						ENDIF
					ENDIF
					sb:Append( replacement )
					prev := line[i - 1]
					LOOP
				ENDIF
				sb:Append( c )
				IF c != ' ' .AND. c != '\t'
					prev := c
				ENDIF
				i++
			ENDDO
			RETURN sb:ToString()

		PRIVATE STATIC METHOD ExpandAbbreviation( name AS STRING, known AS HashSet<STRING>, defined AS HashSet<STRING> ) AS STRING
			IF name:Length < 4 .OR. known:Contains( name ) .OR. defined:Contains( name )
				RETURN name
			ENDIF
			LOCAL found := NULL AS STRING
			FOREACH VAR f IN known
				IF f:StartsWith( name, StringComparison.OrdinalIgnoreCase )
					IF found != NULL
						XPorterLogger.Instance:Information( "Abbreviation " + name + "() matches several VFP functions (" + found + ", " + f + "): left unchanged" )
						RETURN name
					ENDIF
					found := f
				ENDIF
			NEXT
			IF found == NULL
				RETURN name
			ENDIF
			// Keep the style of the code: trans() becomes transform()
			IF name == name:ToLowerInvariant()
				found := found:ToLowerInvariant()
			ENDIF
			XPorterLogger.Instance:Information( "Abbreviated VFP function " + name + "() changed to " + found + "()" )
			RETURN found

		/// <summary>
		/// In VFP a comment ("&&", "*" or NOTE) whose last non-blank character is ';' continues on the next line:
		/// that line is part of the comment (VFP code uses it to comment out a clause: IF x && AND ;).
		/// X# ends the comment at the end of the line, so the next line becomes "&& " + the line. Chains are
		/// followed; lines of TEXT..ENDTEXT blocks are left as they are.
		/// </summary>
		/// <returns>The number of lines that were commented out.</returns>
		PUBLIC STATIC METHOD CommentContinuedComments( lines AS IList<STRING> ) AS INT
			LOCAL changed := 0 AS INT
			LOCAL inText := FALSE AS LOGIC
			FOR VAR i := 0 TO lines:Count - 2
				VAR line := lines[i]
				IF String.IsNullOrEmpty( line )
					LOOP
				ENDIF
				VAR trimmed := line:TrimStart()
				IF inText
					IF StartsWithKeyword( trimmed, "ENDTEXT" )
						inText := FALSE
					ENDIF
					LOOP
				ENDIF
				IF StartsWithKeyword( trimmed, "TEXT" )
					inText := TRUE
					LOOP
				ENDIF
				// After "x = a ;", a line "* b" is code (a multiplication), not a comment
				VAR continuesStatement := i > 0 .AND. CodeConverter.IsContinuedLine( lines[i - 1] )
				IF ! CodeConverter.CommentEndsWithSemicolon( line, continuesStatement )
					LOOP
				ENDIF
				VAR nextLine := lines[i + 1]
				VAR nextTrimmed := IIF( nextLine == NULL, "", nextLine:TrimStart() )
				IF nextTrimmed:Length == 0 .OR. CodeConverter.IsCommentLine( nextTrimmed )
					LOOP
				ENDIF
				lines[i + 1] := nextLine:Substring( 0, nextLine:Length - nextTrimmed:Length ) + "&& " + nextTrimmed
				changed++
				XPorterLogger.Instance:Information( "Line after a comment ending with ';' is part of the comment in VFP: " + nextTrimmed )
			NEXT
			RETURN changed

		// TRUE for a full-line comment: "*", "&&", "//" or NOTE
		PRIVATE STATIC METHOD IsCommentLine( trimmed AS STRING ) AS LOGIC
			RETURN trimmed:StartsWith( "*" ) .OR. trimmed:StartsWith( "&&" ) .OR. trimmed:StartsWith( "//" ) .OR. StartsWithKeyword( trimmed, "NOTE" )

		/// <summary>
		/// TRUE when the line is or ends with a comment ("&&" outside strings, or a full-line "*" / NOTE comment)
		/// whose last non-blank character is ';'. A statement continued with ';' before its "&&" comment is not one.
		/// </summary>
		/// <param name="continuesStatement">TRUE when the line continues the statement of the previous line:
		/// then a leading "*" is an operator, not a comment.</param>
		PUBLIC STATIC METHOD CommentEndsWithSemicolon( line AS STRING, continuesStatement := FALSE AS LOGIC ) AS LOGIC
			IF String.IsNullOrEmpty( line ) .OR. ! line:TrimEnd():EndsWith( ";" )
				RETURN FALSE
			ENDIF
			VAR trimmed := line:TrimStart()
			IF trimmed:StartsWith( "&&" ) .OR. ( ! continuesStatement .AND. ( trimmed:StartsWith( "*" ) .OR. StartsWithKeyword( trimmed, "NOTE" ) ) )
				RETURN TRUE
			ENDIF
			// An inline comment, unless "&&" is inside a string
			LOCAL quote := '\0' AS CHAR
			FOR VAR i := 0 TO line:Length - 2
				VAR c := line[i]
				IF quote != '\0'
					IF c == quote
						quote := '\0'
					ENDIF
				ELSEIF c == '"' .OR. c == '\'' .OR. c == '['
					quote := IIF( c == '[', ']', c )
				ELSEIF c == '&' .AND. line[i+1] == '&'
					// "x = a + ; && comment;" continues the statement: left to IsContinuedLine
					RETURN ! line:Substring( 0, i ):TrimEnd():EndsWith( ";" )
				ENDIF
			NEXT
			RETURN FALSE

		/// <summary>
		/// In VFP {} is an empty date; in X# it is an empty array. {} (blanks allowed inside) becomes { / / }.
		/// Strings and comments are left as they are, and so is Name{} (an X# object creation).
		/// </summary>
		/// <returns>The number of literals that were changed.</returns>
		PUBLIC STATIC METHOD ConvertEmptyDateLiterals( lines AS IList<STRING> ) AS INT
			LOCAL changed := 0 AS INT
			FOR VAR i := 0 TO lines:Count - 1
				VAR line := lines[i]
				IF String.IsNullOrEmpty( line ) .OR. line:IndexOf( '{' ) < 0
					LOOP
				ENDIF
				VAR trimmed := line:TrimStart()
				IF trimmed:StartsWith( "*" ) .OR. trimmed:StartsWith( "&&" ) .OR. trimmed:StartsWith( "//" ) .OR. trimmed:StartsWith( "#" )
					LOOP
				ENDIF
				VAR sb := StringBuilder{ line:Length + 8 }
				LOCAL quote := (CHAR) 0 AS CHAR
				LOCAL prev := (CHAR) 0 AS CHAR
				LOCAL pos := 0 AS INT
				DO WHILE pos < line:Length
					VAR c := line[pos]
					IF quote != (CHAR) 0
						sb:Append( c )
						IF c == quote
							quote := (CHAR) 0
							prev := c
						ENDIF
						pos++
						LOOP
					ENDIF
					IF c == '"' .OR. (INT) c == 39 .OR. ( c == '[' .AND. ! ( Char.IsLetterOrDigit( prev ) .OR. prev == '_' .OR. prev == ')' .OR. prev == ']' ) )
						quote := IIF( c == '[', ']', c )
						sb:Append( c )
						pos++
						LOOP
					ENDIF
					IF c == '&' .AND. pos + 1 < line:Length .AND. line[pos + 1] == '&'
						sb:Append( line:Substring( pos ) )
						EXIT
					ENDIF
					IF c == '{' .AND. ! ( Char.IsLetterOrDigit( prev ) .OR. prev == '_' .OR. prev == '}' )
						VAR j := pos + 1
						DO WHILE j < line:Length .AND. ( line[j] == ' ' .OR. line[j] == '\t' )
							j++
						ENDDO
						IF j < line:Length .AND. line[j] == '}'
							sb:Append( "{ / / }" )
							changed++
							prev := '}'
							pos := j + 1
							LOOP
						ENDIF
					ENDIF
					sb:Append( c )
					IF c != ' ' .AND. c != '\t'
						prev := c
					ENDIF
					pos++
				ENDDO
				lines[i] := sb:ToString()
			NEXT
			RETURN changed

		/// <summary>
		/// In VFP a bare name in an expression is a field (or a variable), never a type. X# binds a name that is also
		/// the name of a type it can see (Type, Double, Label, File...) to the type: LOCATE FOR Type = 1 does not
		/// compile (XS0119). In the FOR and WHILE clauses of commands (LOCATE, SCAN, COUNT, REPLACE...), such a name
		/// used as a value becomes _FIELD->name. Loops (FOR i = ..., FOR EACH, DO WHILE) are not changed, nor are
		/// names declared as LOCAL or LPARAMETERS in the code, x.Name, alias->Name, Name( and Name{.
		/// </summary>
		/// <param name="lines">The source code, changed in place.</param>
		/// <param name="typeNames">The names to change (Data\FieldTypeNames.json).</param>
		/// <returns>The number of names that were changed.</returns>
		PUBLIC STATIC METHOD PrefixTypeNameFields( lines AS IList<STRING>, typeNames AS IList<STRING> ) AS INT
			IF lines == NULL .OR. typeNames == NULL .OR. typeNames:Count == 0
				RETURN 0
			ENDIF
			VAR names := HashSet<STRING>{ typeNames, StringComparer.OrdinalIgnoreCase }
			// A LOCAL or LPARAMETER of that name is bound by X# without error: leave it
			VAR declRegex := System.Text.RegularExpressions.Regex{ "^\s*(?:LOCAL|LPARA\w*)\s+(.*)$", System.Text.RegularExpressions.RegexOptions.IgnoreCase }
			FOREACH VAR line IN lines
				IF line != NULL
					VAR m := declRegex:Match( LocalsCode( line ) )
					IF m:Success .AND. ! System.Text.RegularExpressions.Regex.IsMatch( line, "^\s*LOCAL\s+ARRAY\b", System.Text.RegularExpressions.RegexOptions.IgnoreCase )
						FOREACH VAR item IN SplitLocalsItems( m:Groups[1]:Value:TrimEnd( ';', ' ', '\t' ) )
							names:Remove( LocalsName( item ) )
						NEXT
					ENDIF
				ENDIF
			NEXT
			LOCAL changed := 0 AS INT
			LOCAL inText := FALSE AS LOGIC
			LOCAL i := 0 AS INT
			DO WHILE i < lines:Count
				VAR line := lines[i]
				IF String.IsNullOrEmpty( line )
					i++
					LOOP
				ENDIF
				VAR trimmed := line:TrimStart()
				IF inText
					IF StartsWithKeyword( trimmed, "ENDTEXT" )
						inText := FALSE
					ENDIF
					i++
					LOOP
				ENDIF
				IF StartsWithKeyword( trimmed, "TEXT" )
					inText := TRUE
					i++
					LOOP
				ENDIF
				IF trimmed:StartsWith( "*" ) .OR. trimmed:StartsWith( "&&" ) .OR. trimmed:StartsWith( "//" ) .OR. trimmed:StartsWith( "#" ) .OR. StartsWithKeyword( trimmed, "NOTE" )
					i++
					LOOP
				ENDIF
				// One statement: this line and its continuation lines
				VAR state := TypeNameScan{}
				DO WHILE TRUE
					lines[i] := PrefixTypeNamesInLine( lines[i], names, state, REF changed )
					IF ! IsContinuedLine( lines[i] ) .OR. i + 1 >= lines:Count
						EXIT
					ENDIF
					i++
				ENDDO
				i++
			ENDDO
			RETURN changed

		PRIVATE CLASS TypeNameScan
			// Number of words seen in the statement, the first one, the previous token, and whether we are in a FOR/WHILE clause
			PUBLIC Words := 0 AS INT
			PUBLIC FirstWord := "" AS STRING
			PUBLIC Prev := "" AS STRING
			PUBLIC InClause := FALSE AS LOGIC
		END CLASS

		PRIVATE STATIC METHOD PrefixTypeNamesInLine( line AS STRING, names AS HashSet<STRING>, state AS TypeNameScan, changed REF INT ) AS STRING
			VAR sb := StringBuilder{ line:Length + 16 }
			LOCAL quote := (CHAR) 0 AS CHAR
			LOCAL i := 0 AS INT
			DO WHILE i < line:Length
				VAR c := line[i]
				IF quote != (CHAR) 0
					sb:Append( c )
					IF c == quote
						quote := (CHAR) 0
						state:Prev := "STRING"
					ENDIF
					i++
					LOOP
				ENDIF
				IF c == '"' .OR. (INT) c == 39 .OR. ( c == '[' .AND. ! ( state:Prev == "NAME" .OR. state:Prev == ")" .OR. state:Prev == "]" ) )
					quote := IIF( c == '[', ']', c )
					sb:Append( c )
					i++
					LOOP
				ENDIF
				IF c == '&' .AND. i + 1 < line:Length .AND. line[i + 1] == '&'
					sb:Append( line:Substring( i ) )
					EXIT
				ENDIF
				// .AND. .OR. .NOT. are operators
				IF c == '.'
					VAR m := System.Text.RegularExpressions.Regex.Match( line:Substring( i ), "^\.(AND|OR|NOT)\.", System.Text.RegularExpressions.RegexOptions.IgnoreCase )
					IF m:Success
						sb:Append( m:Value )
						state:Prev := m:Groups[1]:Value:ToUpperInvariant()
						i += m:Length
						LOOP
					ENDIF
				ENDIF
				IF Char.IsLetter( c ) .OR. c == '_'
					VAR start := i
					DO WHILE i < line:Length .AND. ( Char.IsLetterOrDigit( line[i] ) .OR. line[i] == '_' )
						i++
					ENDDO
					VAR name := line:Substring( start, i - start )
					VAR upper := name:ToUpperInvariant()
					// m.name / alias.name / obj.name / alias->name / obj:name are not bare names
					VAR qualified := state:Prev == "." .OR. state:Prev == "->" .OR. state:Prev == ":" .OR. state:Prev == "&"
					IF ! qualified
						state:Words++
						IF state:Words == 1
							state:FirstWord := upper
						ELSEIF ( upper == "FOR" .OR. upper == "WHILE" ) .AND. state:FirstWord != "FOR" .AND. ! ( upper == "WHILE" .AND. state:Words == 2 .AND. state:FirstWord == "DO" )
							state:InClause := TRUE
						ENDIF
					ENDIF
					VAR replacement := name
					IF state:InClause .AND. ! qualified .AND. names:Contains( name ) .AND. IsOperandStart( state:Prev )
						VAR j := i
						DO WHILE j < line:Length .AND. ( line[j] == ' ' .OR. line[j] == '\t' )
							j++
						ENDDO
						VAR nextChar := IIF( j < line:Length, line[j], (CHAR) 0 )
						VAR isArrow := nextChar == '-' .AND. j + 1 < line:Length .AND. line[j + 1] == '>'
						IF nextChar != '(' .AND. nextChar != '.' .AND. nextChar != ':' .AND. nextChar != '{' .AND. nextChar != '[' .AND. ! isArrow
							replacement := "_FIELD->" + name
							changed++
							XPorterLogger.Instance:Information( "Field " + name + " in a FOR/WHILE clause has the name of a type: changed to _FIELD->" + name )
						ENDIF
					ENDIF
					sb:Append( replacement )
					state:Prev := IIF( upper == "AND" .OR. upper == "OR" .OR. upper == "NOT" .OR. upper == "FOR" .OR. upper == "WHILE", upper, "NAME" )
					LOOP
				ENDIF
				sb:Append( c )
				IF c == '-' .AND. i + 1 < line:Length .AND. line[i + 1] == '>'
					sb:Append( '>' )
					state:Prev := "->"
					i += 2
					LOOP
				ENDIF
				// the ; of a continued line is not a token
				IF c != ' ' .AND. c != '\t' .AND. c != ';'
					state:Prev := c:ToString()
				ENDIF
				i++
			ENDDO
			RETURN sb:ToString()

		// The token before a value: an operator, (, comma, or AND/OR/NOT/FOR/WHILE
		PRIVATE STATIC METHOD IsOperandStart( prev AS STRING ) AS LOGIC
			SWITCH prev
			CASE "AND"
			CASE "OR"
			CASE "NOT"
			CASE "FOR"
			CASE "WHILE"
			CASE "="
			CASE "<"
			CASE ">"
			CASE "#"
			CASE "!"
			CASE "+"
			CASE "-"
			CASE "*"
			CASE "/"
			CASE "%"
			CASE "^"
			CASE "$"
			CASE ","
			CASE "("
				RETURN TRUE
			END SWITCH
			RETURN FALSE

		PRIVATE STATIC _fieldTypeNames AS List<STRING>
		/// <summary>
		/// The names of the types X# can see in exported code (Data\FieldTypeNames.json), read once. Used by PrefixTypeNameFields.
		/// </summary>
		PUBLIC STATIC PROPERTY FieldTypeNames AS List<STRING>
			GET
				IF _fieldTypeNames == NULL
					TRY
						_fieldTypeNames := JsonConvert.DeserializeObject<List<STRING>>( File.ReadAllText( XPorterSettings.FieldTypeNamesFile ) )
					CATCH e AS Exception
						XPorterLogger.Instance:Error( "Cannot read " + XPorterSettings.FieldTypeNamesFile + ": " + e:Message )
						_fieldTypeNames := List<STRING>{}
					END TRY
				ENDIF
				RETURN _fieldTypeNames
			END GET
			SET
				_fieldTypeNames := VALUE
			END SET
		END PROPERTY

		/// <summary>
		/// In VFP a LOCAL belongs to the whole procedure: a LOCAL written in a block (IF, FOR, DO WHILE, DO CASE, SCAN,
		/// TRY, WITH) is still visible after the block, and a second LOCAL of the same name does nothing. In X# a LOCAL
		/// belongs to its block: the second LOCAL does not compile, and a LOCAL used after its block fails at run time.
		/// The names a LOCAL repeats are removed from it, and the LOCALs written in a block are declared at the start of
		/// the procedure (after LPARAMETERS); the original line is kept as a comment. Arrays (LOCAL ARRAY, LOCAL a[n])
		/// stay where they are: their size may come from code that runs before them.
		/// </summary>
		/// <returns>The number of LOCAL statements that were changed.</returns>
		PUBLIC STATIC METHOD HoistLocals( lines AS IList<STRING> ) AS INT
			LOCAL changed := 0 AS INT
			VAR inserts := List<KeyValuePair<INT,STRING>>{}
			VAR declared := HashSet<STRING>{ StringComparer.OrdinalIgnoreCase }
			VAR hoisted := List<STRING>{}
			LOCAL hoistKeyword := "LOCAL" AS STRING
			LOCAL depth := 0 AS INT
			LOCAL insertAt := -1 AS INT
			LOCAL insertIndent := "" AS STRING
			LOCAL waitFirst := TRUE AS LOGIC
			LOCAL inText := FALSE AS LOGIC
			LOCAL i := 0 AS INT
			DO WHILE i <= lines:Count
				LOCAL first := i AS INT
				LOCAL last := i AS INT
				LOCAL words := NULL AS STRING[]
				LOCAL scopeEnd := ( i == lines:Count ) AS LOGIC
				IF ! scopeEnd
					VAR text := IIF( lines[i] == NULL, "", lines[i]:Trim() )
					IF inText
						words := LocalsWords( text )
						IF IsVfpKeyword( words[1], "ENDTEXT" )
							inText := FALSE
						ENDIF
						i++
						LOOP
					ENDIF
					DO WHILE last < lines:Count - 1 .AND. IsContinuedLine( lines[last] )
						last++
					ENDDO
					i := last + 1
					IF text:Length == 0 .OR. text:StartsWith( "*" ) .OR. text:StartsWith( "&&" ) .OR. text:StartsWith( "//" ) .OR. text:StartsWith( "#" )
						LOOP
					ENDIF
					words := LocalsWords( text )
					IF words[1] == "NOTE"
						LOOP
					ENDIF
					VAR w0 := words[1]
					VAR w1 := words[2]
					IF IsVfpKeyword( w0, "FUNCTION" ) .OR. IsVfpKeyword( w0, "PROCEDURE" ) .OR. ;
						( ( w0 == "PROTECTED" .OR. w0 == "HIDDEN" ) .AND. ( IsVfpKeyword( w1, "FUNCTION" ) .OR. IsVfpKeyword( w1, "PROCEDURE" ) ) ) .OR. ;
						( w0:Length > 4 .AND. ( "ENDFUNC":StartsWith( w0 ) .OR. "ENDDEFINE":StartsWith( w0 ) ) ) .OR. IsVfpKeyword( w0, "ENDPROC" ) .OR. ;
						( IsVfpKeyword( w0, "DEFINE" ) .AND. w1 == "CLASS" )
						scopeEnd := TRUE
					ENDIF
				ENDIF
				IF scopeEnd
					IF hoisted:Count > 0
						IF insertAt < 0
							insertAt := 0
						ENDIF
						inserts:Add( KeyValuePair<INT,STRING>{ insertAt, insertIndent + hoistKeyword + " " + String.Join( ", ", hoisted ) + "  // VFPXPorter: declared in a block in VFP, where LOCAL is procedure-wide" } )
						hoisted:Clear()
					ENDIF
					declared:Clear()
					depth := 0
					insertAt := -1
					waitFirst := TRUE
					IF first == lines:Count
						EXIT
					ENDIF
					LOOP
				ENDIF
				VAR token := words[1]
				IF waitFirst
					waitFirst := FALSE
					VAR line := lines[first]
					insertIndent := line:Substring( 0, line:Length - line:TrimStart():Length )
					IF IsVfpKeyword( token, "LPARAMETERS" ) .OR. IsVfpKeyword( token, "PARAMETERS" )
						insertAt := last + 1
					ELSE
						insertAt := first
					ENDIF
				ENDIF
				IF IsVfpKeyword( token, "LOCAL" )
					IF HoistLocal( lines, first, last, depth > 0, declared, hoisted )
						changed++
						IF hoisted:Count > 0 .AND. hoistKeyword == "LOCAL"
							hoistKeyword := LocalsKeyword( lines[first] )
						ENDIF
					ENDIF
				ELSEIF token == "IF" .OR. token == "FOR" .OR. token == "TRY" .OR. IsVfpKeyword( token, "SCAN" ) .OR. IsVfpKeyword( token, "WITH" ) .OR. ;
					( token == "DO" .AND. ( IsVfpKeyword( words[2], "WHILE" ) .OR. words[2] == "CASE" ) )
					depth++
				ELSEIF IsVfpKeyword( token, "TEXT" )
					inText := TRUE
				ELSEIF IsVfpKeyword( token, "ENDIF" ) .OR. IsVfpKeyword( token, "ENDDO" ) .OR. IsVfpKeyword( token, "ENDCASE" ) .OR. IsVfpKeyword( token, "ENDFOR" ) .OR. ;
					token == "NEXT" .OR. IsVfpKeyword( token, "ENDSCAN" ) .OR. IsVfpKeyword( token, "ENDTRY" ) .OR. IsVfpKeyword( token, "ENDWITH" )
					depth := Math.Max( 0, depth - 1 )
				ENDIF
			ENDDO
			FOR VAR k := inserts:Count - 1 DOWNTO 0
				lines:Insert( inserts[k]:Key, inserts[k]:Value )
			NEXT
			RETURN changed

		/// <summary>One LOCAL statement (lines first to last): removes the names already declared; in a block, moves the names to hoisted.</summary>
		PRIVATE STATIC METHOD HoistLocal( lines AS IList<STRING>, first AS INT, last AS INT, inBlock AS LOGIC, declared AS HashSet<STRING>, hoisted AS List<STRING> ) AS LOGIC
			VAR code := StringBuilder{}
			FOR VAR k := first TO last
				VAR part := LocalsCode( lines[k] ):Trim()
				IF k < last .AND. part:EndsWith( ";" )
					part := part:Substring( 0, part:Length - 1 )
				ENDIF
				code:Append( part ):Append( ' ' )
			NEXT
			VAR statement := code:ToString():Trim()
			VAR keywordMatch := System.Text.RegularExpressions.Regex.Match( statement, "^[A-Za-z_]\w*" )
			VAR rest := statement:Substring( keywordMatch:Length ):Trim()
			VAR restWords := LocalsWords( rest )
			IF IsVfpKeyword( restWords[1], "ARRAY" )
				rest := rest:Substring( System.Text.RegularExpressions.Regex.Match( rest, "^[A-Za-z_]\w*" ):Length )
				FOREACH VAR item IN SplitLocalsItems( rest )
					declared:Add( LocalsName( item ) )
				NEXT
				RETURN FALSE
			ENDIF
			VAR keep := List<STRING>{}
			VAR removed := List<STRING>{}
			VAR moved := List<STRING>{}
			FOREACH VAR item IN SplitLocalsItems( rest )
				VAR name := LocalsName( item )
				IF name:Length == 0
					keep:Add( item )
					LOOP
				ENDIF
				VAR after := item:Substring( item:IndexOf( name ) + name:Length ):TrimStart()
				IF after:StartsWith( "[" ) .OR. after:StartsWith( "(" )
					keep:Add( item )
					declared:Add( name )
				ELSEIF declared:Contains( name )
					removed:Add( name )
				ELSEIF inBlock
					moved:Add( item )
					declared:Add( name )
				ELSE
					keep:Add( item )
					declared:Add( name )
				ENDIF
			NEXT
			IF removed:Count == 0 .AND. moved:Count == 0
				RETURN FALSE
			ENDIF
			VAR note := ""
			IF removed:Count > 0
				note := String.Join( ", ", removed ) + " already declared"
			ENDIF
			IF moved:Count > 0
				VAR movedNames := List<STRING>{}
				FOREACH VAR item IN moved
					movedNames:Add( LocalsName( item ) )
					hoisted:Add( item )
				NEXT
				note += IIF( note:Length > 0, "; ", "" ) + String.Join( ", ", movedNames ) + " declared at the start of the procedure"
			ENDIF
			VAR firstLine := lines[first]
			VAR indent := firstLine:Substring( 0, firstLine:Length - firstLine:TrimStart():Length )
			IF keep:Count > 0
				lines[first] := indent + statement:Substring( 0, keywordMatch:Length ) + " " + String.Join( ", ", keep ) + "  // VFPXPorter: " + note + "; was: " + firstLine:Trim()
			ELSE
				lines[first] := indent + "// " + firstLine:TrimStart() + "  // VFPXPorter: " + note
			ENDIF
			FOR VAR k := first + 1 TO last
				lines[k] := indent + "// " + lines[k]:TrimStart()
			NEXT
			XPorterLogger.Instance:Information( "LOCAL (VFP: procedure-wide): " + note + ": " + firstLine:Trim() )
			RETURN TRUE

		/// <summary>The first two words of a statement, in upper case ("" when missing).</summary>
		PRIVATE STATIC METHOD LocalsWords( text AS STRING ) AS STRING[]
			VAR m := System.Text.RegularExpressions.Regex.Match( text, "^([A-Za-z_]\w*)\s*([A-Za-z_]\w*)?" )
			IF ! m:Success
				RETURN <STRING>{ "", "" }
			ENDIF
			RETURN <STRING>{ m:Groups[1]:Value:ToUpperInvariant(), m:Groups[2]:Value:ToUpperInvariant() }

		/// <summary>VFP accepts a keyword abbreviated to 4 letters or more.</summary>
		PRIVATE STATIC METHOD IsVfpKeyword( token AS STRING, keyword AS STRING ) AS LOGIC
			IF token == keyword
				RETURN TRUE
			ENDIF
			RETURN token:Length >= 4 .AND. token:Length < keyword:Length .AND. keyword:StartsWith( token )

		/// <summary>The LOCAL keyword as written (local, LOCAL, Local).</summary>
		PRIVATE STATIC METHOD LocalsKeyword( line AS STRING ) AS STRING
			VAR m := System.Text.RegularExpressions.Regex.Match( line:TrimStart():TrimStart( '/', ' ' ), "^[A-Za-z_]\w*" )
			RETURN IIF( m:Success .AND. m:Value:ToUpperInvariant() == "LOCAL", m:Value, "LOCAL" )

		/// <summary>The code of a line, without its &amp;&amp; comment.</summary>
		PRIVATE STATIC METHOD LocalsCode( line AS STRING ) AS STRING
			IF line == NULL
				RETURN ""
			ENDIF
			LOCAL quote := '\0' AS CHAR
			FOR VAR k := 0 TO line:Length - 2
				VAR c := line[k]
				IF quote != '\0'
					IF c == quote
						quote := '\0'
					ENDIF
				ELSEIF c == '"' .OR. c == '\''
					quote := c
				ELSEIF c == '&' .AND. line[k+1] == '&'
					RETURN line:Substring( 0, k )
				ENDIF
			NEXT
			RETURN line

		/// <summary>The items of a LOCAL statement, split on the commas that are not inside () or [].</summary>
		PRIVATE STATIC METHOD SplitLocalsItems( text AS STRING ) AS List<STRING>
			VAR items := List<STRING>{}
			VAR current := StringBuilder{}
			LOCAL level := 0 AS INT
			FOREACH c AS CHAR IN text
				IF c == '(' .OR. c == '['
					level++
				ELSEIF c == ')' .OR. c == ']'
					level--
				ENDIF
				IF c == ',' .AND. level == 0
					items:Add( current:ToString():Trim() )
					current:Clear()
				ELSE
					current:Append( c )
				ENDIF
			NEXT
			IF current:ToString():Trim():Length > 0
				items:Add( current:ToString():Trim() )
			ENDIF
			RETURN items

		/// <summary>The variable name at the start of a LOCAL item (VFP accepts LOCAL m.name).</summary>
		PRIVATE STATIC METHOD LocalsName( item AS STRING ) AS STRING
			VAR m := System.Text.RegularExpressions.Regex.Match( item:Trim(), "^(?:[Mm]\s*\.\s*)?([A-Za-z_]\w*)" )
			RETURN IIF( m:Success, m:Groups[1]:Value, "" )

		PRIVATE STATIC METHOD StartsWithKeyword(text AS STRING, keyword AS STRING) AS LOGIC
			IF text:Length < keyword:Length
				RETURN FALSE
			ENDIF
			IF String.Compare(text, 0, keyword, 0, keyword:Length, StringComparison.OrdinalIgnoreCase) != 0
				RETURN FALSE
			ENDIF
			IF text:Length == keyword:Length
				RETURN TRUE   // exact match, nothing follows
			ENDIF
			VAR nextChar := text[keyword:Length]
			RETURN !Char.IsLetterOrDigit(nextChar) .AND. nextChar != '_'

		// We will enumerate the lines of source code
		PRIVATE METHOD ChangeStatement( ) AS VOID
			LOCAL line AS STRING
			LOCAL startLine := 0 AS INT
			LOCAL toBeContinued := FALSE AS LOGIC
			// First, process Parent Call

			FOR VAR i := 0 TO SELF:Source:Count-1
				line := SELF:Source[i]
				// TODO : Try to do this only once...will be three times faster...
				IF SELF:_keepOriginal
					IF line:TrimEnd():EndsWith(";")
						toBeContinued := TRUE
					ELSE
						IF toBeContinued
							toBeContinued := FALSE
						ELSE
							startLine := i
						ENDIF
					ENDIF
				ENDIF
				// Change Statement to Statement
				FOREACH VAR statement IN SELF:Statements
					line := SELF:SearchAndReplace( startLine, line, statement, statement+"()", null, true, SELF:_convertStatementOnlyIfLast )
				NEXT
				//
				SELF:Source[i] := line
			NEXT

			RETURN
		END METHOD

		/// <summary>
		/// Search for a String and replace it by something else.
		/// Take care we don't have a letter or an underscore before the searched string
		/// and that it doesn't ends with an open parenthesis.
		/// (May be we could do that with a RegEx ??)
		/// </summary>
		/// <param name="lineNumber">The LineNumber in the Original code source List of String</param>
		/// <param name="line">The source itself</param>
		/// <param name="search">What we search</param>
		/// <param name="replace">What it will be replaced by</param>
		/// <param name="extra"></param>
		/// <param name="strictSize">Check that after searched string we don't have a (, or char, or a digit, or a _</param>
		/// <param name="onlyIfLast">Replace only if Statement is the last thing on Line</param>
		/// <returns></returns>
		PRIVATE METHOD SearchAndReplace( lineNumber AS INT, line AS STRING, search AS STRING, replace AS STRING, extra AS STRING, strictSize := FALSE AS LOGIC, onlyIfLast := FALSE AS LOGIC ) AS STRING
			LOCAL useExtra AS LOGIC
			LOCAL c AS Char
			LOCAL amp := false AS LOGIC
			LOCAL inSearch AS INT
			// quoteChar tracks the delimiter of the current open string literal (\0 = not in string).
			// VFP supports three string delimiters: "...", '...' and [...] (closes with ]).
			// Using a single matching-delimiter approach prevents apostrophes inside "it's" from
			// prematurely closing the string, which the old toggle-on-any-quote logic got wrong.
			LOCAL quoteChar := (CHAR)0 AS CHAR
			// Check for line starting with * or &&
			VAR tmp := line:TrimStart()
			IF tmp:StartsWith("*") .OR. tmp:StartsWith("&&")
				RETURN line
			ENDIF
			// Save current line
			VAR org := line
			TRY
				useExtra := !String.IsNullOrEmpty( extra )
				inSearch := 0
				//
				VAR pos := -1
				WHILE TRUE
					pos++
					IF pos >= line:Length
						EXIT
					ENDIF
					// Get one char
					c := line[ pos ]
					// String literal detection: track opening delimiter and only close on its match.
					// '[' opens a bracket string that closes with ']'.
					IF c:CompareTo('"')==0 .OR. (INT)c==39 .OR. c:CompareTo('[')==0 .OR. c:CompareTo(']')==0
						IF quoteChar == (CHAR)0
							IF c:CompareTo(']') != 0  // ']' alone cannot open a string
								quoteChar := IIF( c:CompareTo('[')==0, ']', c )
							ENDIF
						ELSEIF c == quoteChar
							quoteChar := (CHAR)0
						ENDIF
					ENDIF
					IF quoteChar != (CHAR)0
						LOOP
					ENDIF
					// Start of Comment ?
					IF ( c:CompareTo('&')==0 )
						IF !amp
							amp := true
						else
							// Comment, bye
							EXIT
						endif
					else
						amp := false
					endif
					//
					IF Char.ToUpperInvariant(c) != Char.ToUpperInvariant( search[ inSearch ] )
						inSearch := 0
						LOOP
					ENDIF
					// pos == 3
					// inSearch == 3
					// 012345
					// abcdef
					//  bcd
					inSearch++
					IF inSearch == search:Length
						// We found the Search String
						// Check we don't have a Character (a-z) in front of "this.", to avoid var like "moveThis."
						// and for the same reason check for underscore
						VAR startPos := pos - (inSearch-1)
						IF ( startPos > 0 )
							IF search[0]:CompareTo('.')!=0 .AND. ( Char.IsLetter(line[startPos-1]) .OR. line[startPos-1]:CompareTo('_')==0 )
								inSearch := 0
								LOOP
							ENDIF
						ENDIF
						IF strictSize
							IF pos+1 < line:Length
								IF line[pos+1]:CompareTo('(')==0 .OR. ;
								   Char.IsLetterOrDigit(line[pos+1]) .OR. ;
								   line[pos+1]:CompareTo('_')==0
									inSearch := 0
									loop
								ENDIF
							ENDIF
						ENDIF
						// and replace
						VAR eol := String.Empty
						IF pos+1 < line:Length
							eol := line:Substring( pos+1 )
						ENDIF
						IF (!onlyIfLast) .OR. (onlyIfLast .AND. String.IsNullOrWhiteSpace(eol))
							line := line.Substring(0,startPos) + replace
							IF useExtra
								line += extra
							ENDIF
							pos := line:Length
							line += eol
						ENDIF
						// and reset
						inSearch := 0
					ENDIF
				ENDDO
			CATCH e AS Exception
				XPorterLogger.Instance:Warning("SearchAndReplace: Failed to convert line, using original")
				XPorterLogger.Instance:Verbose("Original line: " + org)
				XPorterLogger.Instance:Verbose("Exception: " + e:Message)
				line := org
			END TRY
			//
			RETURN line


		PRIVATE METHOD CheckForProcedureName(procedureName AS STRING) AS VOID
			LOCAL isComment := FALSE AS LOGIC
			LOCAL needPrototype := TRUE AS LOGIC
			//LOCAL viewCode := FALSE AS LOGIC
			//
			FOREACH line AS STRING IN SELF:Source
				IF String.IsNullOrEmpty( line )
					LOOP
				ENDIF
				VAR currentLine := line:Trim()
				IF currentLine:StartsWith("*")
					IF currentLine:EndsWith(";")
						isComment := TRUE
					ENDIF
					LOOP
				ELSEIF currentLine:StartsWith("#")
					LOOP
				ENDIF
				IF isComment
					IF currentLine:EndsWith(";")
						isComment := TRUE
					ELSE
						isComment := FALSE
					ENDIF
					LOOP
				ENDIF
				IF currentLine:StartsWith("PROCEDURE ") .OR. currentLine:StartsWith("FUNCTION ")
					needPrototype := FALSE
				ELSEIF currentLine:StartsWith("DEFINE ")
					needPrototype := FALSE
				ENDIF
				EXIT
			NEXT
			//
			IF needPrototype
				SELF:Source:Insert( 0, "** VFPXPorter -=> Add procedure name." )
				SELF:Source:Insert( 0, "PROCEDURE " + procedureName )
			ENDIF

		// Returns the index of the first && comment that is not inside a string literal,
		// starting search at startPos. Returns -1 if none found.
		PRIVATE METHOD FindComment( line AS STRING, startPos AS INT ) AS INT
			LOCAL quoteChar := (CHAR)0 AS CHAR
			LOCAL i AS INT
			i := startPos
			DO WHILE i < line:Length
				LOCAL c := line[i] AS CHAR
				IF quoteChar == (CHAR)0
					IF c == '"' .OR. (INT)c == 39 .OR. c == '['
						quoteChar := IIF( c == '[', ']', c )
					ELSEIF c == '&' .AND. i + 1 < line:Length .AND. line[i+1] == '&'
						RETURN i
					ENDIF
				ELSEIF c == quoteChar
					quoteChar := (CHAR)0
				ENDIF
				i++
			ENDDO
			RETURN -1

		// Scans the line for a pattern: .<colorPropName><spaces>=<not=> outside strings/comments.
		// Returns the index of the first character of the RHS expression (after the =), or -1.
		// Also returns the index of the dot via dotPos.
		PRIVATE METHOD FindColorAssignment( line AS STRING, dotPos REF INT ) AS INT
			LOCAL quoteChar := (CHAR)0 AS CHAR
			LOCAL amp := FALSE AS LOGIC
			LOCAL i AS INT
			i := 0
			DO WHILE i < line:Length
				LOCAL c := line[i] AS CHAR
				// track string literals
				IF quoteChar == (CHAR)0
					IF c == '"' .OR. (INT)c == 39 .OR. c == '['
						quoteChar := IIF( c == '[', ']', c )
						i++ ; LOOP
					ENDIF
				ELSE
					IF c == quoteChar
						quoteChar := (CHAR)0
					ENDIF
					i++ ; LOOP
				ENDIF
				// track comments
				IF c == '&'
					IF amp
						RETURN -1   // rest of line is comment
					ENDIF
					amp := TRUE
                    i++ ; LOOP
				ELSE
					amp := FALSE
				ENDIF
				// look for dot
				IF c != '.'
					i++ ; LOOP
				ENDIF
				// found a dot — check if followed by a known color property
				LOCAL propStart := i + 1 AS INT
				LOCAL matched := "" AS STRING
				FOREACH prop AS STRING IN SELF:ColorProperties
					LOCAL propEnd := propStart + prop:Length AS INT
					IF propEnd <= line:Length
						LOCAL candidate := line:Substring( propStart, prop:Length ):ToLower() AS STRING
						IF candidate == prop:ToLower()
							// make sure it's not part of a longer identifier
							IF propEnd < line:Length
								LOCAL nextClr := line[propEnd] AS CHAR
								IF Char.IsLetterOrDigit(nextClr) .OR. nextClr == '_'
									LOOP
								ENDIF
							ENDIF
							matched := prop
							EXIT
						ENDIF
					ENDIF
				NEXT
				IF String.IsNullOrEmpty(matched)
					i++ ; LOOP
				ENDIF
				// found the property — skip spaces, expect = but not ==
				LOCAL eqIdx := propStart + matched:Length AS INT
				DO WHILE eqIdx < line:Length .AND. line[eqIdx] == ' '
					eqIdx++
				ENDDO
				IF eqIdx >= line:Length .OR. line[eqIdx] != '='
					i++ ; LOOP
				ENDIF
				IF eqIdx + 1 < line:Length .AND. line[eqIdx+1] == '='
					i++ ; LOOP   // == comparison, not assignment
				ENDIF
				// also skip if RHS already starts with VFPTools.ColorFromVFP
				LOCAL rhsStart := eqIdx + 1 AS INT
				DO WHILE rhsStart < line:Length .AND. line[rhsStart] == ' '
					rhsStart++
				ENDDO
				IF rhsStart < line:Length
					LOCAL remaining := line:Substring(rhsStart) AS STRING
					IF remaining:ToLower():StartsWith("VFPTools.ColorFromVFP(")
						RETURN -1
					ENDIF
				ENDIF
				dotPos := i
				RETURN rhsStart
			ENDDO
			RETURN -1

		// Converts assignments to color properties in the current Source lines:
		//   obj.BackColor = expr  →  obj.BackColor = VFPTools.ColorFromVFP(expr)
		PRIVATE METHOD ChangeColorProperties() AS VOID
			FOR VAR i := 0 TO SELF:Source:Count - 1
				LOCAL line := SELF:Source[i] AS STRING
				// skip empty lines and full-line comments
				LOCAL trimmed := line:TrimStart() AS STRING
				IF String.IsNullOrEmpty(trimmed) .OR. trimmed:StartsWith("*") .OR. trimmed:StartsWith("&&")
					LOOP
				ENDIF
				LOCAL dotPos := 0 AS INT
				LOCAL rhsStart := SELF:FindColorAssignment(line, REF dotPos) AS INT
				IF rhsStart < 0
					LOOP
				ENDIF
				// separate RHS expression from trailing comment
				LOCAL commentIdx := SELF:FindComment(line, rhsStart) AS INT
				LOCAL rhs AS STRING
				LOCAL comment AS STRING
				IF commentIdx >= 0
					rhs     := line:Substring(rhsStart, commentIdx - rhsStart):TrimEnd()
					comment := " " + line:Substring(commentIdx)
				ELSE
					rhs     := line:Substring(rhsStart):TrimEnd()
					comment := String.Empty
				ENDIF
				IF String.IsNullOrWhiteSpace(rhs)
					LOOP
				ENDIF
				// rebuild: prefix + VFPTools.ColorFromVFP(rhs) + comment
				LOCAL prefix := line:Substring(0, rhsStart) AS STRING
				SELF:Source[i] := prefix + "VFPTools.ColorFromVFP((int)" + rhs + ")" + comment
			NEXT

		// Returns the index of the last physical line of the (possibly ";"-continued)
		// logical statement starting at startIndex.
		PRIVATE METHOD FindLogicalStatementEnd( startIndex AS INT ) AS INT
			LOCAL i := startIndex AS INT
			DO WHILE i < SELF:Source:Count .AND. CodeConverter.IsContinuedLine( SELF:Source[i] )
				i++
			ENDDO
			RETURN Math.Min( i, SELF:Source:Count - 1 )

		// Comments out every physical line from startIndex to endIndex (inclusive),
		// preserving each line's own indentation.
		PRIVATE METHOD CommentLines( startIndex AS INT, endIndex AS INT, prefix := "// " AS STRING ) AS VOID
			LOCAL i AS INT
			FOR i := startIndex TO endIndex
				LOCAL line := SELF:Source[i] AS STRING
				LOCAL trimmed := line:TrimStart() AS STRING
				LOCAL indent := line:Substring(0, line:Length - trimmed:Length) AS STRING
				SELF:Source[i] := indent + prefix + trimmed
			NEXT

		// Comments out EXTERNAL declarations (EXTERNAL PROCEDURE/FUNCTION/ARRAY/CLASS ...).
		// These only hint the VFP Project Manager about an otherwise-undefined reference so it
		// won't flag it; they have no meaning in a compiled build and EXTERNAL is not a known
		// X# keyword, so left as-is they raise a compiler error. Handles ";" line continuation
		// by commenting every physical line of the statement, not just the first.
		PRIVATE METHOD CommentExternalDeclarations() AS VOID
			LOCAL i := 0 AS INT
			DO WHILE i < SELF:Source:Count
				LOCAL trimmed := SELF:Source[i]:TrimStart() AS STRING
				IF trimmed:StartsWith("*") .OR. trimmed:StartsWith("&&") .OR. String.IsNullOrEmpty(trimmed)
					i++
					LOOP
				ENDIF
				IF StartsWithKeyword(trimmed:ToUpperInvariant(), "EXTERNAL")
					LOCAL endIndex := SELF:FindLogicalStatementEnd(i) AS INT
					SELF:CommentLines(i, endIndex)
					i := endIndex + 1
				ELSE
					i++
				ENDIF
			ENDDO

		// Comments out DLL-import DECLARE statements (DECLARE [cType] FuncName IN LibName ...).
		// These register an external DLL entry point; X# has no equivalent statement, so left
		// as-is they raise a compiler error. NOTE: DECLARE is also a VFP synonym for DIMENSION
		// when declaring an array (e.g. "DECLARE MyArray(10)") — that form must be left alone,
		// so only statements with a standalone "IN" keyword (the DLL form's required clause,
		// which may itself be on a ";"-continued line) are commented out.
		/// <summary>
		/// Types in LPARAMETERS / PARAMETERS / LOCAL / PUBLIC declarations ("tnSize AS Integer", "toBrush AS Brush",
		/// "loXML AS MSXML2.DOMDocument") are only IntelliSense hints in VFP: nothing is enforced and an omitted
		/// parameter is .F.. X# would enforce them (an omitted INT parameter is 0) or not know them (Integer, Number,
		/// VFP class or COM names...), so they all become AS USUAL.
		/// Continued lines (";") are handled; strings and && comments are left alone.
		/// </summary>
		PRIVATE METHOD ConvertDeclarationTypes() AS VOID
			LOCAL i := 0 AS INT
			DO WHILE i < SELF:Source:Count
				VAR trimmed := SELF:Source[i]:TrimStart():ToUpperInvariant()
				IF StartsWithKeyword( trimmed, "LPARAMETERS" ) .OR. StartsWithKeyword( trimmed, "PARAMETERS" ) .OR. ;
						StartsWithKeyword( trimmed, "LOCAL" ) .OR. StartsWithKeyword( trimmed, "PUBLIC" )
					VAR endIndex := SELF:FindLogicalStatementEnd( i )
					FOR VAR j := i TO endIndex
						SELF:Source[j] := CodeConverter.ConvertDeclarationTypesInLine( SELF:Source[j] )
					NEXT
					i := endIndex + 1
				ELSE
					i++
				ENDIF
			ENDDO

		/// <summary>
		/// VFP accepts the m. prefix on declared parameters: "PROCEDURE Foo( m.tnX, m.tcY )", "LPARAMETERS m.tnX",
		/// "PARAMETERS m.tnX". X# does not: in a parameter list it is a syntax error, and "PARAMETERS m.tnX"
		/// compiles but leaves tnX empty. The prefix is removed in these declarations (continued lines included);
		/// m.name in the code itself is left alone.
		/// </summary>
		PRIVATE METHOD StripParameterMDot() AS VOID
			LOCAL i := 0 AS INT
			DO WHILE i < SELF:Source:Count
				IF CodeConverter.IsParameterDeclaration( SELF:Source[i] )
					VAR endIndex := SELF:FindLogicalStatementEnd( i )
					FOR VAR j := i TO endIndex
						SELF:Source[j] := CodeConverter.StripParameterMDotInLine( SELF:Source[j] )
					NEXT
					i := endIndex + 1
				ELSE
					i++
				ENDIF
			ENDDO

		/// <summary>
		/// TRUE for the first line of a parameter declaration: LPARAMETERS, PARAMETERS, or a FUNCTION / PROCEDURE
		/// header (also PROC, FUNC, and with PROTECTED / HIDDEN before it).
		/// </summary>
		PUBLIC STATIC METHOD IsParameterDeclaration( line AS STRING ) AS LOGIC
			IF String.IsNullOrEmpty( line )
				RETURN FALSE
			ENDIF
			VAR words := System.Text.RegularExpressions.Regex.Matches( line:TrimStart():ToUpperInvariant(), "^[A-Z_]\w*(\s+[A-Z_]\w*)?" )
			IF words:Count == 0
				RETURN FALSE
			ENDIF
			VAR parts := words[0]:Value:Split( <CHAR>{ ' ', '\t' }, StringSplitOptions.RemoveEmptyEntries )
			VAR w0 := parts[1]
			IF w0 == "PROTECTED" .OR. w0 == "HIDDEN"
				IF parts:Length < 2
					RETURN FALSE
				ENDIF
				w0 := parts[2]
			ELSEIF IsVfpKeyword( w0, "LPARAMETERS" ) .OR. IsVfpKeyword( w0, "PARAMETERS" )
				RETURN TRUE
			ENDIF
			RETURN IsVfpKeyword( w0, "FUNCTION" ) .OR. IsVfpKeyword( w0, "PROCEDURE" )

		PRIVATE STATIC _paramMDot := System.Text.RegularExpressions.Regex{ "(?<![\w.])[mM]\.(?=[A-Za-z_])" } AS System.Text.RegularExpressions.Regex

		/// <summary>
		/// Removes the m. prefix of the names in one line of a parameter declaration (see <see cref="StripParameterMDot" />).
		/// Text in strings or after an &amp;&amp; comment is not changed.
		/// </summary>
		PUBLIC STATIC METHOD StripParameterMDotInLine( line AS STRING ) AS STRING
			IF String.IsNullOrEmpty( line )
				RETURN line
			ENDIF
			VAR sb := System.Text.StringBuilder{}
			VAR code := System.Text.StringBuilder{}
			LOCAL quote := '\0' AS CHAR
			LOCAL k := 0 AS INT
			DO WHILE k < line:Length
				VAR c := line[k]
				IF quote != '\0'
					sb:Append( c )
					IF c == quote
						quote := '\0'
					ENDIF
				ELSEIF c == '"' .OR. c == '\'' .OR. c == '['
					sb:Append( _paramMDot:Replace( code:ToString(), "" ) )
					code:Clear()
					quote := IIF( c == '[', ']', c )
					sb:Append( c )
				ELSEIF c == '&' .AND. k + 1 < line:Length .AND. line[k+1] == '&'
					EXIT
				ELSE
					code:Append( c )
				ENDIF
				k++
			ENDDO
			// a line that starts with m. (a continued parameter list) is matched by the look-behind too
			sb:Append( _paramMDot:Replace( code:ToString(), "" ) )
			IF k < line:Length
				sb:Append( line:Substring( k ) )
			ENDIF
			RETURN sb:ToString()

		PRIVATE STATIC _vfpTypeClause := System.Text.RegularExpressions.Regex{ ;
			"\bAS\s+(?!USUAL\b)[A-Z_][A-Z0-9_]*(\.[A-Z_][A-Z0-9_]*)*\b(\s+OF\s+[^,;]+)?", ;
			System.Text.RegularExpressions.RegexOptions.IgnoreCase } AS System.Text.RegularExpressions.Regex

		/// <summary>
		/// Replaces "AS <type or class> [OF <library>]" by "AS USUAL" in the code part of one line of a declaration
		/// (see <see cref="ConvertDeclarationTypes" />). Text in strings or after an && comment is not changed.
		/// </summary>
		PUBLIC STATIC METHOD ConvertDeclarationTypesInLine( line AS STRING ) AS STRING
			IF String.IsNullOrEmpty( line )
				RETURN line
			ENDIF
			// Split off an && comment (outside strings)
			LOCAL code := line AS STRING
			LOCAL comment := "" AS STRING
			LOCAL quote := '\0' AS CHAR
			FOR VAR k := 0 TO line:Length - 2
				VAR c := line[k]
				IF quote != '\0'
					IF c == quote
						quote := '\0'
					ENDIF
				ELSEIF c == '"' .OR. c == '\'' .OR. c == '['
					quote := IIF( c == '[', ']', c )
				ELSEIF c == '&' .AND. line[k+1] == '&'
					code := line:Substring( 0, k )
					comment := line:Substring( k )
					EXIT
				ENDIF
			NEXT
			RETURN _vfpTypeClause:Replace( code, "AS USUAL" ) + comment

		/// <summary>
		/// VFP accepts "#INCLUDE file.h"; X# needs the file name quoted: "#include ""file.h""".
		/// An #include of FOXPRO.H is commented out: its constants are defined in XSharp.VFP.
		/// </summary>
		PRIVATE METHOD QuoteIncludeDirectives() AS VOID
			FOR VAR i := 0 TO SELF:Source:Count - 1
				SELF:Source[i] := HeaderFiles.ConvertIncludeLine( SELF:Source[i] )
			NEXT

		PRIVATE METHOD CommentDeclareStatements() AS VOID
			LOCAL i := 0 AS INT
			DO WHILE i < SELF:Source:Count
				LOCAL trimmed := SELF:Source[i]:TrimStart() AS STRING
				IF trimmed:StartsWith("*") .OR. trimmed:StartsWith("&&") .OR. String.IsNullOrEmpty(trimmed)
					i++
					LOOP
				ENDIF
				IF StartsWithKeyword(trimmed:ToUpperInvariant(), "DECLARE")
					LOCAL endIndex := SELF:FindLogicalStatementEnd(i) AS INT
					LOCAL hasIn := FALSE AS LOGIC
					LOCAL j AS INT
					FOR j := i TO endIndex
						IF SELF:ContainsKeyword(SELF:Source[j], "IN")
							hasIn := TRUE
							EXIT
						ENDIF
					NEXT
					IF hasIn
						// Marked: DllDeclarations generates the X# declaration and wrapper of the function
						SELF:CommentLines(i, endIndex, DllDeclarations.Marker)
					ENDIF
					i := endIndex + 1
				ELSE
					i++
				ENDIF
			ENDDO

		// Returns TRUE if keyword occurs as a standalone word (not part of a longer identifier)
		// outside string literals and && comments.
		PRIVATE METHOD ContainsKeyword( line AS STRING, keyword AS STRING ) AS LOGIC
			LOCAL quoteChar := (CHAR)0 AS CHAR
			LOCAL upperLine := line:ToUpperInvariant() AS STRING
			LOCAL upperKeyword := keyword:ToUpperInvariant() AS STRING
			LOCAL i := 0 AS INT
			DO WHILE i < line:Length
				LOCAL c := line[i] AS CHAR
				IF quoteChar != (CHAR)0
					IF c == quoteChar
						quoteChar := (CHAR)0
					ENDIF
					i++
					LOOP
				ENDIF
				IF c == '"' .OR. (INT)c == 39 .OR. c == '['
					quoteChar := IIF( c == '[', ']', c )
					i++
					LOOP
				ENDIF
				IF c == '&' .AND. i+1 < line:Length .AND. line[i+1] == '&'
					RETURN FALSE
				ENDIF
				IF i + upperKeyword:Length <= upperLine:Length .AND. ;
				   upperLine:Substring(i, upperKeyword:Length) == upperKeyword
					LOCAL beforeOk := (i == 0) .OR. ;
						!( Char.IsLetterOrDigit(line[i-1]) .OR. line[i-1] == '_' ) AS LOGIC
					LOCAL afterPos := i + upperKeyword:Length AS INT
					LOCAL afterOk := (afterPos >= line:Length) .OR. ;
						!( Char.IsLetterOrDigit(line[afterPos]) .OR. line[afterPos] == '_' ) AS LOGIC
					IF beforeOk .AND. afterOk
						RETURN TRUE
					ENDIF
				ENDIF
				i++
			ENDDO
			RETURN FALSE

		// Normalizes the legacy Xbase comparison-operator synonyms "=<" and "=>" (meaning
		// "<=" and ">=" respectively) to their unambiguous canonical form. Left as-is, a
		// literal "=>" surviving into generated X# source can be mis-lexed as the lambda-arrow
		// token (or as a #command/#translate result-pattern separator), breaking compilation.
		PRIVATE METHOD NormalizeLegacyOperators() AS VOID
			FOR VAR i := 0 TO SELF:Source:Count - 1
				SELF:Source[i] := SELF:NormalizeLegacyOperatorsInLine( SELF:Source[i] )
			NEXT

		// Scans a single line outside string literals and && comments, swapping every
		// standalone "=<" / "=>" pair for "<=" / ">=".
		PRIVATE METHOD NormalizeLegacyOperatorsInLine( line AS STRING ) AS STRING
			LOCAL trimmed := line:TrimStart() AS STRING
			IF String.IsNullOrEmpty(trimmed) .OR. trimmed:StartsWith("*") .OR. trimmed:StartsWith("&&")
				RETURN line
			ENDIF
			LOCAL quoteChar := (CHAR)0 AS CHAR
			LOCAL sb := StringBuilder{ line:Length } AS StringBuilder
			LOCAL i := 0 AS INT
			DO WHILE i < line:Length
				LOCAL c := line[i] AS CHAR
				IF quoteChar != (CHAR)0
					sb:Append(c)
					IF c == quoteChar
						quoteChar := (CHAR)0
					ENDIF
					i++
					LOOP
				ENDIF
				IF c == '"' .OR. (INT)c == 39 .OR. c == '['
					quoteChar := IIF( c == '[', ']', c )
					sb:Append(c)
					i++
					LOOP
				ENDIF
				// Rest of line is a && comment: copy verbatim and stop scanning.
				IF c == '&' .AND. i+1 < line:Length .AND. line[i+1] == '&'
					sb:Append( line:Substring(i) )
					EXIT
				ENDIF
				// "=<" / "=>" -> "<=" / ">="
				IF c == '=' .AND. i+1 < line:Length .AND. ( line[i+1] == '<' .OR. line[i+1] == '>' )
					sb:Append( line[i+1] )
					sb:Append( '=' )
					i += 2
					LOOP
				ENDIF
				sb:Append(c)
				i++
			ENDDO
			RETURN sb:ToString()

		// Rewrites "Name." to "Name->" for every alias in AliasTypeCollisions (AliasTypeCollisions.json).
		// These are cursor/alias names known to collide with a resolvable .NET/X# type (e.g. "Currency"),
		// which would otherwise make the compiler bind "Name.field" as a static member access instead of
		// a DBF alias field access. "->" is unambiguous and never resolves as a type/namespace path.
		PRIVATE METHOD ChangeAliasTypeCollisions() AS VOID
			IF SELF:AliasTypeCollisions == NULL .OR. SELF:AliasTypeCollisions:Count == 0
				RETURN
			ENDIF
			FOR VAR i := 0 TO SELF:Source:Count-1
				LOCAL line := SELF:Source[i] AS STRING
				FOREACH VAR aliasName IN SELF:AliasTypeCollisions
					line := SELF:SearchAndReplace( i, line, aliasName+".", aliasName+"->", NULL, FALSE, FALSE )
				NEXT
				SELF:Source[i] := line
			NEXT
			RETURN

		METHOD ToString() AS STRING
			VAR code := StringBuilder{ }
			//code:AppendLine( SELF:Definition )
			FOREACH VAR line IN Source
				code:AppendLine( line )
			NEXT
			RETURN code:ToString()


	END CLASS

	CLASS ReverseInt IMPLEMENTS IComparer<INT>

		PUBLIC METHOD Compare( x AS INT, y AS INT ) AS INT
			IF ( x > y )
				RETURN -1
			ELSE
				IF ( x < y )
					RETURN 1
				ENDIF
			ENDIF
			RETURN 0
	END CLASS


END NAMESPACE // VFPXPorterLib
