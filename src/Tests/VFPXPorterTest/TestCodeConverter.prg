// Note: Inside Visual Studio you should open the Test - Windows - Test Explorer Window
// From there you can run the tests and see which tests succeeded and which tests failed
//
USING System
USING System.Collections.Generic
USING System.Linq
USING System.Text
using Microsoft.VisualStudio.TestTools.UnitTesting
USING VFPXPorterLib

BEGIN NAMESPACE VFPXPorterTest
	[TestClass]	;
	CLASS TestCodeConverter
		CONSTRUCTOR()  STRICT
			RETURN
			
		METHOD GetStatements() AS List<String>
			VAR stmt := List<String>{}
			stmt:Add( "Refresh" )
			stmt:Add( "Release" )
			stmt:Add( "Click" )
			RETURN stmt

		METHOD GetCode1() AS STRING
			LOCAL code AS STRING
			TEXT TO code
PROCEDURE RefreshMe
luResult=this.Refresh
			ENDTEXT
			RETURN code

		METHOD GetCode1_2() AS STRING
			LOCAL code AS STRING
			TEXT TO code
PROCEDURE GetCode1_2
luResult=this.Refresh
			ENDTEXT
			RETURN code

		METHOD GetCode2() AS STRING
			LOCAL code AS STRING
			TEXT TO code
PROCEDURE RefreshMe
luResult=this.Refresh2
			ENDTEXT
			RETURN code

		METHOD GetCode3() AS STRING
			LOCAL code AS STRING
			TEXT TO code
PROCEDURE RefreshMe
RELEASE This
			ENDTEXT
			RETURN code
					
					
		METHOD GetCode4() AS STRING
			LOCAL code AS STRING
			TEXT TO code
PROCEDURE RefreshMe
DO CASE
	CASE lcCommand=="refresh"
		luResult=this.Refresh2()
	CASE lcCommand=="releasehost"
		luResult=this.ReleaseHost()
	CASE lcCommand=="runaction"
		luResult=this.RunAction(lcParam1)
ENDCASE
RELEASE This
			ENDTEXT
			RETURN code

			
		[TestMethod];
		[TestCategory("CodeConverter tests")];
		METHOD CheckProcName AS VOID  STRICT
			VAR cv := CodeConverter{ false, false, false, true, true }
			cv:Statements := SELF:GetStatements()
			//
			cv:ProcessProcedure( SELF:GetCode1(), __FUNCTION__ )
			Assert.AreEqual( true, cv:Source:Count > 1 )
			If  cv:Source:Count > 1
				 Assert.AreEqual( "PROCEDURE RefreshMe", cv:Source[0] )
			ENDIF
			RETURN

		[TestMethod];
		[TestCategory("CodeConverter tests")];
		METHOD CheckAddParenthesis1() AS VOID  STRICT
			VAR cv := CodeConverter{ false, false, true, true, true }
			cv:Statements := SELF:GetStatements()
			//
			VAR testItemCode := TestItemCode{}
			VAR testItem := testItemCode:SCXVCXItemCreation(null,SELF:GetCode1())
			//
			Assert.AreEqual( 1, testItem:XPortedCode:Events:Count )
			//
			VAR evtCode := testItem:XPortedCode:Events[0]
			Assert.AreEqual( "RefreshMe", evtCode:Name )
			//
			cv:ProcessEvent( evtCode )
			Assert.AreEqual(1, cv:Source:Count )
			Assert.AreEqual(true, cv:Source[0]:EndsWith("()"))
			RETURN

		[TestMethod];
		[TestCategory("CodeConverter tests")];
		METHOD CheckAddParenthesis2() AS VOID  STRICT
			VAR cv := CodeConverter{ false, false, true, true, true }
			cv:Statements := SELF:GetStatements()
			//
			VAR testItemCode := TestItemCode{}
			VAR testItem := testItemCode:SCXVCXItemCreation(null,SELF:GetCode1_2())
			//
			Assert.AreEqual( 1, testItem:XPortedCode:Events:Count )
			//
			VAR evtCode := testItem:XPortedCode:Events[0]
			Assert.AreEqual( "GetCode1_2", evtCode:Name )
			//
			cv:ProcessEvent( evtCode )
			Assert.AreEqual(1, cv:Source:Count )
			Assert.AreEqual(true, cv:Source[0]:EndsWith("()"))
			RETURN

		[TestMethod];
		[TestCategory("CodeConverter tests")];
		METHOD CheckAddParenthesis3() AS VOID  STRICT
			VAR cv := CodeConverter{ false, false, true, true, true }
			cv:Statements := SELF:GetStatements()
			//
			VAR testItemCode := TestItemCode{}
			VAR testItem := testItemCode:SCXVCXItemCreation(null,SELF:GetCode3())
			//
			Assert.AreEqual( 1, testItem:XPortedCode:Events:Count )
			//
			VAR evtCode := testItem:XPortedCode:Events[0]
			Assert.AreEqual( "RefreshMe", evtCode:Name )
			//
			cv:ProcessEvent( evtCode )
			Assert.AreEqual(1, cv:Source:Count )
			Assert.AreEqual(true, cv:Source[0]:IndexOf("()") == -1 )
			RETURN

		// #ELIF -> #ELSE + nested #IF, one more #ENDIF per #ELIF (VFP's xmllistener)
		[TestMethod];
		[TestCategory("CodeConverter tests")];
		METHOD CheckExpandElif() AS VOID  STRICT
			VAR lines := List<STRING>{ <STRING>{ ;
				"   #IF OUTPUTXML = OUTPUTXML_RAW", ;
				"      x = 1", ;
				"   #ELIF OUTPUTXML = OUTPUTXML_DOTNET  && comment", ;
				"      x = 2", ;
				"   #ELSE", ;
				"      x = 3", ;
				"   #ENDIF", ;
				"y = 1" } }
			Assert.IsTrue( CodeConverter.ExpandElif( lines ) )
			VAR expected := <STRING>{ ;
				"   #IF OUTPUTXML = OUTPUTXML_RAW", ;
				"      x = 1", ;
				"   #ELSE", ;
				"   #IF OUTPUTXML = OUTPUTXML_DOTNET  && comment", ;
				"      x = 2", ;
				"   #ELSE", ;
				"      x = 3", ;
				"   #ENDIF", ;
				"   #ENDIF", ;
				"y = 1" }
			Assert.AreEqual( String.Join( "|", expected ), String.Join( "|", lines ) )
			RETURN

		// Two #ELIF, a nested block without #ELIF, #IFDEF, lower case: each block gets its own count
		[TestMethod];
		[TestCategory("CodeConverter tests")];
		METHOD CheckExpandElifNested() AS VOID  STRICT
			VAR lines := List<STRING>{ <STRING>{ ;
				"#if A", ;
				"#ifdef B", ;
				"#endif", ;
				"#elif C", ;
				"#elif D", ;
				"#endif", ;
				"#IF E", ;
				"#ENDIF" } }
			Assert.IsTrue( CodeConverter.ExpandElif( lines ) )
			VAR expected := <STRING>{ ;
				"#if A", ;
				"#ifdef B", ;
				"#endif", ;
				"#else", ;
				"#if C", ;
				"#else", ;
				"#if D", ;
				"#endif", ;
				"#endif", ;
				"#endif", ;
				"#IF E", ;
				"#ENDIF" }
			Assert.AreEqual( String.Join( "|", expected ), String.Join( "|", lines ) )
			// No #ELIF: nothing changes; an #ELIF without #IF is left as it is
			VAR other := List<STRING>{ <STRING>{ "#IF A", "#ENDIF", "#ELIF B" } }
			Assert.IsFalse( CodeConverter.ExpandElif( other ) )
			Assert.AreEqual( "#IF A|#ENDIF|#ELIF B", String.Join( "|", other ) )
			RETURN

		// #IF calling a function: X# cannot evaluate it, it becomes #IF .F. with the original condition in a comment
		[TestMethod];
		[TestCategory("CodeConverter tests")];
		METHOD CheckDisableFunctionIf() AS VOID  STRICT
			VAR lines := List<STRING>{ <STRING>{ ;
				e"#if(\"4\" $ OS())", ;
				"   #IF VERSION(5) >= 900  && comment", ;
				"#IF OUTPUTXML = 0", ;
				"#IF A AND (B = 1) .OR. NOT (C)", ;
				e"#IF \"x(\" $ MODE", ;
				"#IFDEF FOO", ;
				"#define X OS()", ;
				"x = OS()" } }
			Assert.AreEqual( 2, CodeConverter.DisableFunctionIf( lines ) )
			VAR expected := <STRING>{ ;
				e"#if .F.  // VFPXPorter: was #if(\"4\" $ OS())", ;
				"   #IF .F.  // VFPXPorter: was #IF VERSION(5) >= 900  && comment", ;
				"#IF OUTPUTXML = 0", ;
				"#IF A AND (B = 1) .OR. NOT (C)", ;
				e"#IF \"x(\" $ MODE", ;
				"#IFDEF FOO", ;
				"#define X OS()", ;
				"x = OS()" }
			Assert.AreEqual( String.Join( "|", expected ), String.Join( "|", lines ) )
			RETURN

		// VFP accepts abbreviated function names (4 letters or more); X# needs the full name
		[TestMethod];
		[TestCategory("CodeConverter tests")];
		METHOD CheckExpandFunctionAbbreviations() AS VOID  STRICT
			VAR functions := List<STRING>{ <STRING>{ "TRANSFORM", "ALLTRIM", "EVALUATE", "REPLICATE", "STRTRAN", "STRTOFILE", "CURSORGETPROP", "CURSORSETPROP", "UPPER" } }
			VAR lines := List<STRING>{ <STRING>{ ;
				"x = trans(nValue, '999')", ;
				"y = ALLTR(cText) + Transf(1)", ;
				"z = EVAL(cExpr)", ;
				"w = REPL('-', 10) + UPPER(c)", ;
				e"s = \"trans(1)\" + 'alltr(x)' + [eval(y)]", ;
				"o.Trans(1)", ;
				"o:Alltr(1)", ;
				"CREATE CURSOR (lcAlias) (F1 C(10))", ;
				"a = STRT(c, 'a', 'b')", ;
				"b = arr[1] + Trans(arr[2])", ;
				"c = &cMacro(1)", ;
				"d = TRAN(1)  && alltr(x) in a comment", ;
				"* evalu(x) in a comment", ;
				"TEXT TO cXml NOSHOW", ;
				"trans(1)", ;
				"ENDTEXT", ;
				"e = MyFunc(1) + Tra(1) + TRANSFORMX(1)", ;
				"FUNCTION MyFunc", ;
				"f = Uppe(c)" } }
			Assert.AreEqual( 8, CodeConverter.ExpandFunctionAbbreviations( lines, functions ) )
			VAR expected := <STRING>{ ;
				"x = transform(nValue, '999')", ;
				"y = ALLTRIM(cText) + TRANSFORM(1)", ;
				"z = EVALUATE(cExpr)", ;
				"w = REPLICATE('-', 10) + UPPER(c)", ;
				e"s = \"trans(1)\" + 'alltr(x)' + [eval(y)]", ;
				"o.Trans(1)", ;
				"o:Alltr(1)", ;
				"CREATE CURSOR (lcAlias) (F1 C(10))", ;
				"a = STRT(c, 'a', 'b')", ;
				"b = arr[1] + TRANSFORM(arr[2])", ;
				"c = &cMacro(1)", ;
				"d = TRANSFORM(1)  && alltr(x) in a comment", ;
				"* evalu(x) in a comment", ;
				"TEXT TO cXml NOSHOW", ;
				"trans(1)", ;
				"ENDTEXT", ;
				"e = MyFunc(1) + Tra(1) + TRANSFORMX(1)", ;
				"FUNCTION MyFunc", ;
				"f = UPPER(c)" }
			Assert.AreEqual( String.Join( "|", expected ), String.Join( "|", lines ) )
			RETURN

		// A function or DLL function of the code wins over a VFP function it abbreviates
		[TestMethod];
		[TestCategory("CodeConverter tests")];
		METHOD CheckExpandFunctionAbbreviationsDefined() AS VOID  STRICT
			VAR functions := List<STRING>{ <STRING>{ "TRANSFORM", "EVALUATE" } }
			VAR lines := List<STRING>{ <STRING>{ ;
				"x = Trans(1) + Eval(2)", ;
				"PROCEDURE Trans", ;
				"DECLARE INTEGER GetX IN user32 AS Eval" } }
			Assert.AreEqual( 0, CodeConverter.ExpandFunctionAbbreviations( lines, functions ) )
			Assert.AreEqual( "x = Trans(1) + Eval(2)", lines[0] )
			RETURN

		// VFP expands macros before compiling the line: a date literal built from macros becomes EVALUATE()
		[TestMethod];
		[TestCategory("CodeConverter tests")];
		METHOD CheckConvertMacroDateLiterals() AS VOID  STRICT
			VAR lines := List<STRING>{ <STRING>{ ;
				"RETURN TTOC({^&lcYear./&lcMonth./&lcDay. &lcHour.:&lcMinute.:&lcSecond.})", ;
				"d = {^&y-&m-&d}", ;
				"e = {^2026/12/15} + {^&(cExpr)}", ;
				e"s = \"{^&lcYear.}\"  && {^&x.}", ;
				"* t = {^&lcYear.}" } }
			Assert.AreEqual( 2, CodeConverter.ConvertMacroDateLiterals( lines ) )
			VAR expected := <STRING>{ ;
				e"RETURN TTOC(EVALUATE(\"{^\" + lcYear + \"/\" + lcMonth + \"/\" + lcDay + \" \" + lcHour + \":\" + lcMinute + \":\" + lcSecond + \"}\"))", ;
				e"d = EVALUATE(\"{^\" + y + \"-\" + m + \"-\" + d + \"}\")", ;
				"e = {^2026/12/15} + {^&(cExpr)}", ;
				e"s = \"{^&lcYear.}\"  && {^&x.}", ;
				"* t = {^&lcYear.}" }
			Assert.AreEqual( String.Join( "|", expected ), String.Join( "|", lines ) )
			RETURN

		[TestMethod];
		METHOD CheckHoistLocals() AS VOID  STRICT
			// the _frxcursor case: a repeated name is removed, a new one in a block is declared after LPARAMETERS
			VAR lines := List<STRING>{ <STRING>{ ;
				"lparameter tcXml", ;
				"local curSel, cAddColumns", ;
				"if used( m.tmpAlias )", ;
				"	local cAddColumns, i", ;
				"	for i = 1 to fcount()", ;
				"	endfor", ;
				"endif", ;
				"local curSel" } }
			Assert.AreEqual( 2, CodeConverter.HoistLocals( lines ) )
			VAR expected := <STRING>{ ;
				"lparameter tcXml", ;
				"local i  // VFPXPorter: declared in a block in VFP, where LOCAL is procedure-wide", ;
				"local curSel, cAddColumns", ;
				"if used( m.tmpAlias )", ;
				"	// local cAddColumns, i  // VFPXPorter: cAddColumns already declared; i declared at the start of the procedure", ;
				"	for i = 1 to fcount()", ;
				"	endfor", ;
				"endif", ;
				"// local curSel  // VFPXPorter: curSel already declared" }
			Assert.AreEqual( String.Join( "|", expected ), String.Join( "|", lines ) )
			RETURN

		[TestMethod];
		METHOD CheckPrefixTypeNameFields() AS VOID  STRICT
			// names of types used as fields in FOR/WHILE clauses get _FIELD->; loops, qualified names, calls and strings don't
			VAR names := List<STRING>{ <STRING>{ "Type", "Double", "Label", "File" } }
			VAR lines := List<STRING>{ <STRING>{ ;
				"LOCATE FOR FRXRecno = RECNO(""FRX"") AND ;", ;
				"   EMPTY(Name) AND Type = 5", ;
				"COUNT ALL FOR INLIST(ObjType, 5, 8) AND ;", ;
				"   Double AND Resoid # 1 TO m.liTally", ;
				"FOR Type = 1 TO 3", ;
				"DO WHILE Type < 3", ;
				"SCAN FOR m.Type = 1 .AND. FRX.Type = 2 .AND. FRX->Type = 3 .AND. Type(""x"") = ""C""", ;
				"REPORT FORM x FOR Label = 1 TO FILE y", ;
				"? Type", ;
				"LOCATE FOR Type = 'File' && Type", ;
				"SCAN WHILE .NOT. Double" } }
			Assert.AreEqual( 5, CodeConverter.PrefixTypeNameFields( lines, names ) )
			VAR expected := <STRING>{ ;
				"LOCATE FOR FRXRecno = RECNO(""FRX"") AND ;", ;
				"   EMPTY(Name) AND _FIELD->Type = 5", ;
				"COUNT ALL FOR INLIST(ObjType, 5, 8) AND ;", ;
				"   _FIELD->Double AND Resoid # 1 TO m.liTally", ;
				"FOR Type = 1 TO 3", ;
				"DO WHILE Type < 3", ;
				"SCAN FOR m.Type = 1 .AND. FRX.Type = 2 .AND. FRX->Type = 3 .AND. Type(""x"") = ""C""", ;
				"REPORT FORM x FOR _FIELD->Label = 1 TO FILE y", ;
				"? Type", ;
				"LOCATE FOR _FIELD->Type = 'File' && Type", ;
				"SCAN WHILE .NOT. _FIELD->Double" }
			Assert.AreEqual( String.Join( "|", expected ), String.Join( "|", lines ) )
			// a LOCAL of that name is left alone
			lines := List<STRING>{ <STRING>{ "LOCAL m.Label, x", "LOCATE FOR Label = 1 AND Type = 2" } }
			Assert.AreEqual( 1, CodeConverter.PrefixTypeNameFields( lines, names ) )
			Assert.AreEqual( "LOCATE FOR Label = 1 AND _FIELD->Type = 2", lines[1] )
			RETURN

		[TestMethod];
		METHOD CheckEmptyDateLiterals() AS VOID  STRICT
			VAR lines := List<STRING>{ <STRING>{ "d = {}", "x = DTOT( { } )", "c = ""{}"" && {}", "o = Foo{}", "a = {^2020-01-01}" } }
			Assert.AreEqual( 2, CodeConverter.ConvertEmptyDateLiterals( lines ) )
			VAR expected := <STRING>{ "d = { / / }", "x = DTOT( { / / } )", "c = ""{}"" && {}", "o = Foo{}", "a = {^2020-01-01}" }
			Assert.AreEqual( String.Join( "|", expected ), String.Join( "|", lines ) )
			RETURN

		[TestMethod];
		METHOD CheckHoistLocalsProcedures() AS VOID  STRICT
			// each procedure has its own LOCALs; arrays, TEXT blocks and abbreviated keywords; partly kept statements
			VAR lines := List<STRING>{ <STRING>{ ;
				"* comment", ;
				"PROCEDURE One", ;
				"	DO WHILE .T.", ;
				"		LOCAL x AS String, laA[n]", ;
				"	ENDD", ;
				"	TEXT TO c NOSHOW", ;
				"	IF", ;
				"	ENDTEXT", ;
				"	LOCAL x, y", ;
				"ENDPROC", ;
				"FUNCTION Two(a)", ;
				"	LOCAL x", ;
				"	SCAN", ;
				"		LOCAL ARRAY laB[3]", ;
				"	ENDSCAN", ;
				"	LOCAL laB, z", ;
				"ENDFUNC", ;
				"PROCEDURE Three", ;
				"LOCAL m.lcA, m.lcB, ;", ;
				"      m.lcC", ;
				"IF .T.", ;
				"   LOCAL m.lcB", ;
				"ENDIF" } }
			Assert.AreEqual( 4, CodeConverter.HoistLocals( lines ) )
			VAR expected := <STRING>{ ;
				"* comment", ;
				"PROCEDURE One", ;
				"	LOCAL x AS String  // VFPXPorter: declared in a block in VFP, where LOCAL is procedure-wide", ;
				"	DO WHILE .T.", ;
				"		LOCAL laA[n]  // VFPXPorter: x declared at the start of the procedure; was: LOCAL x AS String, laA[n]", ;
				"	ENDD", ;
				"	TEXT TO c NOSHOW", ;
				"	IF", ;
				"	ENDTEXT", ;
				"	LOCAL y  // VFPXPorter: x already declared; was: LOCAL x, y", ;
				"ENDPROC", ;
				"FUNCTION Two(a)", ;
				"	LOCAL x", ;
				"	SCAN", ;
				"		LOCAL ARRAY laB[3]", ;
				"	ENDSCAN", ;
				"	LOCAL z  // VFPXPorter: laB already declared; was: LOCAL laB, z", ;
				"ENDFUNC", ;
				"PROCEDURE Three", ;
				"LOCAL m.lcA, m.lcB, ;", ;
				"      m.lcC", ;
				"IF .T.", ;
				"   // LOCAL m.lcB  // VFPXPorter: lcB already declared", ;
				"ENDIF" }
			Assert.AreEqual( String.Join( "|", expected ), String.Join( "|", lines ) )
			RETURN

	END CLASS
END NAMESPACE
