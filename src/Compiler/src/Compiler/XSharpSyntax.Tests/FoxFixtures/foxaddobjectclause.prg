* FoxPro class members: ADD OBJECT clauses
DEFINE CLASS Container AS Form
	ADD OBJECT oButton AS CommandButton
	ADD OBJECT oText AS TextBox NOINIT
	ADD OBJECT oLabel AS Label WITH Caption = "Name", Left = 10
	ADD OBJECT PROTECTED oHidden AS Label WITH Visible = .F.
ENDDEFINE
