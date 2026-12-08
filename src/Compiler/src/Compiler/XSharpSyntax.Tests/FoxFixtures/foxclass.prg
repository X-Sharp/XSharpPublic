* FoxPro class definitions: the header forms of DEFINE CLASS
DEFINE CLASS Plain AS Custom
ENDDEFINE

DEFINE CLASS Derived AS Plain OF mylib OLEPUBLIC
	cName = "x"
ENDDEFINE

define class Third as Plain
	nCount = 0
end define

DEFINE CLASS NoBase
	nValue = 1
ENDDEFINE

* attributes, the class modifier STATIC (the lexer makes any other word behind DEFINE an ID), a namespace-qualified name,
* type parameters with a constraint
[Serializable] DEFINE STATIC CLASS Fixtures.Generic.Box<T> AS Plain OF mylib WHERE T IS NEW()
	nSize = 0
ENDDEFINE
