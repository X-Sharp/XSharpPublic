* FoxPro class members: initialised fields (foxfield)
DEFINE CLASS Fields AS Custom
	Height = 10
	Caption = "Hello"
	Visible = .T.
	Total = 1 + 2
	PROTECTED Width = 20 AS Integer
	HIDDEN FIELD cText = "abc" AS String
	oChild.Name = "child"
	[Obsolete] Weight = 5
ENDDEFINE
