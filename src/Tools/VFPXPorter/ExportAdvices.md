
### Moving your VFP App to XSharp

After conversion, the newly created Visual Studio Project contains the definition of **VFP2XS** symbol.  
This means that you can already prepare your VFP code to XSharp using code construction like :  
~~~
    #ifndef VFP2XS
    * This is the original VFP code
    this.Label1.ForeColor = RGB(255,0,0)
    #else
    * This is the code that WinForms will need when compiled with XSharp
    this.Label1.ForeColor = System.Drawing.Color.FromARGB(255,0,0) 
    #endif
~~~ 

### Choosing the project format (Classic / SDK)

The **Project format** setting (Settings, *Project* tab, or `-projectFormat:` on the command line)
decides how the `.xsproj` files are written. Both formats contain the same files, references and
compiler options; the converted code is identical.

| | Classic (default) | SDK-style |
|---|---|---|
| Project file | MSBuild 2003 format (`ToolsVersion="4.0"`) | `<Project Sdk="Microsoft.NET.Sdk">` |
| Target | .NET Framework (`Framework version`, default 4.7.2) | any target framework: `net472`, `net48`, `net8.0-windows`, … |
| X# runtime | `Reference` + `HintPath` to `C:\Program Files (x86)\XSharp\Assemblies` | the `XSharp.VFP` NuGet package (or the installed assemblies, .NET Framework targets only) |
| .NET 8 | no | yes (`net8.0-windows`) |

Things to know about SDK-style projects:

- **X# must be installed** on every machine that builds the exported solution. The X# installer
  registers its MSBuild support (`XSharp.BeforeCommon.Props` in the MSBuild *ImportBefore* folders),
  and that is how an SDK project finds the X# compiler. Nothing in the generated project does it.
- **The X# packages come from the X# installation.** By default the package version is the one
  installed (`C:\Program Files (x86)\XSharp\Nuget`, registered as the *XSharp Offline Packages*
  NuGet source). One package, `XSharp.VFP`, is enough: it contains `XSharp.VFP.UI` and brings
  `XSharp.RT` and `XSharp.Core`. If the X# installation is not found, `Version="*"` is written
  instead: on a machine without the offline source, that can pick an older package from nuget.org
  (2.24, which has no .NET 8 build).
- **Files are listed explicitly**, as in a classic project: the project sets
  `EnableDefaultItems=false`, so **a file you add to the folder is not compiled until you add it
  to the project** (in Visual Studio: *Include in Project*). This keeps the `Backup` folder and the
  library subfolders out of the main project.
- The project starts with an `ItemGroup` labelled *"Remove the items added by the X# SDK props"*
  (`<Compile Remove="@(Compile)" />`, …). **Keep it**: the X# SDK props add every
  `*.designer.prg`, `*.resx`, `*.rc` and header file of the folder tree even when default items
  are disabled, which would duplicate the listed files (error MSB3105).
- **.NET 8**: use `net8.0-windows` (WinForms needs the `-windows` target). Code that compiles for
  .NET Framework may still need changes for .NET 8 (removed APIs, different behaviours); the
  exporter does not check this.

The **Solution format** setting is independent: `.sln`, or `.slnx` for Visual Studio 2022 17.13
and later. Both work with both project formats.

### Converting from VFP
#### Common troubles
Please find here a list of the common troubles we will face when converting your VFP GUI code to X# and WinForms.

### Events & Methods naming

When converting your Application from VFP to X# & WinForms, you have to keep in mind that these two "worlds" are using a different point-of view to your Form.  

In *VFP*, **events** are routed to the **Controls**.  
So we could consider that, for eg, each button on the Form has it's own class that INHERIT from the base-class CommandButton, and is an instance of that particular class: So you can override Events and Methods that that level, and it gives you a lot of control on what's happening there.  
In *WinForms*, **events** are routed to the Owner of the Controls: The **Form**  
So, the usage is to prefix the EventHandlers and Methods with the name of the Control.  
If  *button1* is raising a *click* event, the name of the handler is *button1_click*.  

If a *Form* is raising a event, as the *Form* is the class, the name will be *nameOfTheForm_Event*.  
You can change that via an exporter setting:
- Prefix Event methods with FORM name

#### Start() Function
The generated code contains a Start() Function, which is the Startup Object of the generated application.
If you are also using a Start() Function in your VFP Code, you will have to rename it after export.  

#### _SCREEN, _VFP and _MSYSMENU
These VFP system variables are `GLOBAL`s of the X# runtime (`XSharp.VFP.UI`), assigned by the generated `Start()`
function, so the main program and the exported class libraries share them. A project exported with an older version
of VFPXPorter declares its own `GLOBAL _Screen`, `_vfp` and `_MSYSMENU` in `VFPStart.prg`: remove those lines (or
export again), otherwise the libraries see `NULL`.

#### Init() Method
With VFP, the Init() method is called when an object is created.  
With X#, calling the Constructor() of a class (with the MyClass\{} syntax), won't automatically called the Init() Method.  
This process is emulated by the InitType.prg template that is used during export.  
With Controls, the Init() Method is called when the Handle is created. This code is generated by the InitType.prg template used during export.

#### Colors
*Unfortunately, these cannot be handled automatically as 
it would break the Windows Forms designer in Visual Studio.*

Setting a BackColor or ForeColor with an RGB, like :
~~~
    this.Label1.ForeColor = RGB(255,0,0)
~~~  
Should be converted to :
~~~
    this.Label1.ForeColor = System.Drawing.Color.FromARGB( 255,0,0) )
~~~  

BUT.... If you had a function called RGB() that returns a System.Drawing.Color in a PRG file, in the Tools folder of the Exporter, it will be part of your Exported Solution, and it will supersede the XSharp Runtime definition, and that will do the trick !!
   
#### Method Call without parenthesis
In X#, a Property holds a Value that is set/get with the equal sign, while a Method contains code that is executed when called : And you can make the difference because Method call ends with parenthesis.  

While this is allowed in VFP, you will have to correct that in X#
~~~~
    this.Refresh
~~~~
Should be corrected as
~~~~
    this.Refresh()
~~~~
These can be corrected at export time, if you check the "Convert Statement to Call" in settings.  
The handled statements are in the *Statements.json* file

#### Cursor/Alias name colliding with a .NET/X# type

If a Cursor or Workarea Alias in your VFP app happens to share its name with a resolvable
.NET/X# type — e.g. a cursor called `Currency` — code like:
~~~~
    ? Currency.theField
~~~~
will fail to compile, because X# binds `Currency.theField` as a static member access on the
`Currency` type instead of a DBF field access, and the type has no such member.

Add the colliding name to *AliasTypeCollisions.json* and re-export: every occurrence of
`Currency.` in converted code will be rewritten to `Currency->`, the unambiguous alias-field
operator, which never resolves as a type/namespace path:
~~~~
    ? Currency->theField
~~~~
This is the same kind of collision the `ClassNamePrefix` setting solves for class names vs.
cursor aliases — here the fix is per-name and lives in the JSON file instead.

#### Form Properties casing
In order to modify a Form with the **Windows Form Designer** in Visual Studio, the Properties must respect the WinForm casing.
So, you may have to add some properties to the PropRules.json in order to automatically convert them.  
That's why *ShowInTaskBar* appears in the rules as *ShowInTaskbar*. (Note the lowercased b)

> The following points have been addressed with the VFP2WinForms.json Rules
>#### Access to Parent
>The Parent Property is already defined in Windows Forms, and is strongly typed to a System.Windows.Forms.Control object.
>To avoid troubles, and ease the port of applications, the support library contains a property called _Parent that access the Control's parent, but as an weakly typed Object.  
>This will forced X# to a late-bound call, and could help in resolving access to ported code.  
>The call to _Parent is automatically generated by the XPorter.  
>
>#### Calling an Object Event in Your Code
>A with Parent, you may sometimes call directly Event handlers in your VFP code.  
>This might be problematic, and for eg a direct call to the **Click** event of a button will fail.  
>~~~~
>This.Parent.cmd_prec.Click
>~~~~
>During export, the **This** will be turned to **ThisObject**, the parent 
>

#### User-defined properties and `_access` / `_assign` methods

Each user-defined property of a class is exported as an X# `PROPERTY` with a storage field named `__<property>`:

```xsharp
PROTECTED __appname AS USUAL
PUBLIC PROPERTY appname AS USUAL GET SELF:__appname SET SELF:appname_vfpassign( value )
```

- The property and its storage are always `USUAL`, whatever the default value: a VFP property can hold any type
  (a property defaulting to `.F.` often holds an object later, a number can exceed the `LONG` range).
- A VFP `<property>_access` / `<property>_assign` method is exported as `<property>_vfpaccess` / `<property>_vfpassign`,
  and the property calls it. (The X# FoxPro dialect only strips these suffixes, which creates a method with the
  same name as the property.)
- Inside these two methods, `This.<property>` is the storage field, as in VFP.
- Class defaults are written to the storage field: as in VFP, they do not call the `_assign` method.
- VFP stores a default as text: a value that is not a number, a logical, `.NULL.`, a `{date}`, an `(expression)`
  or an already delimited string is a character value and is exported quoted (`GDI+ FFC Library` -> `"GDI+ FFC Library"`).
  An empty value becomes `""`.
- Exported projects use `/vo3`, so properties are virtual: a subclass with an `_access`/`_assign` method for an
  inherited property overrides it.
- Native properties of `ReportListener` (`QuietMode`, `OutputType`, `ListenerType`, …) are handled the same way: the
  first exported class with an `_access`/`_assign` for one declares its storage, its subclasses override the property.
- Not handled: `_access`/`_assign` methods of the native properties of other classes (`Caption`, …): they are exported
  but not called, and the log has a Warning. Arrays (`DIMENSION`) stay fields.

#### VFP commands handled by VFPCmd.xh

- `ERROR nError [, cText]` and `ERROR cText` throw a `XSharp.VFP.UI.VFPErrorException` (`VFPError.prg`, copied into the
  project): `ErrorNo` is the VFP error number (1098 for a text), `Message` and `Details` are filled in. A variable named
  `error` is not affected.
- `CAST( x AS O )`: the X# `CAST` rule does not list the Object type; a temporary rule turns it into `(OBJECT) x`.
  The other `CAST` types are handled by X# itself.

#### Typed declarations

In `LPARAMETERS`, `PARAMETERS`, `LOCAL` and `PUBLIC`, types (`AS Integer`, `AS Number`, `AS String`, `AS Logical`,
`AS Object [OF lib]`, `AS Array`…, and class or COM names: `AS Form`, `AS Brush`, `AS MSXML2.DOMDocument`) are only
IntelliSense hints in VFP: nothing is checked and an omitted parameter is `.F.`. X# would enforce them (an omitted `INT`
parameter is `0`, an object parameter must have that class) or not know them (VFP type names, VFP class names, COM
interfaces), so the exporter writes `AS USUAL` instead.

#### `m.` on declared parameters

VFP accepts the `m.` prefix on declared parameters: `PROCEDURE Foo( m.tnX, m.tcY )`, `LPARAMETERS m.tnX`,
`PARAMETERS m.tnX`. X# does not: in a parameter list it is a syntax error, and `PARAMETERS m.tnX` compiles but leaves
`tnX` empty. The exporter removes the prefix in these declarations (continued lines included); `m.name` in the code
itself is kept.

#### DLL functions (DECLARE ... IN)

VFP declares DLL functions with a `DECLARE ... IN` statement that runs inside the code. X# only accepts `DECLARE` at
file level, cannot pass an untyped variable by reference (`f(@n)`) to a typed parameter, and marshals strings as text
where VFP passes their bytes. So the exporter:

- comments the statements out in the code (`//DLL DECLARE ...`);
- writes one `<Project>.DllDeclarations.prg` per project with, for each function used by that project, a
  `DECLARE ... AS __dll_<Name>` and an `INTERNAL FUNCTION <Name>(...) AS USUAL CLIPPER` wrapper with the VFP name (or its
  `AS` alias). The wrapper converts the arguments like VFP, passes strings as bytes (Windows code page, binary buffers
  survive) and copies the values passed with `@` back (`VFPDll.prg`, copied into the project);
- finds the real DLL and entry point when exporting, as VFP does when the statement runs: `WIN32API` means kernel32,
  gdi32, user32, mpr and advapi32, and the `A` (ANSI) entry point is used when the name has none (`CreateIC` ->
  `CreateICA`). A function not found on the export machine is kept as written, with a warning in the log;
- merges a function declared several times: a parameter is by reference if any declaration passes it with `@`; other
  differences keep the first declaration, with a warning.

A `string @` parameter gets the whole buffer back, with the length of the string that was passed, as in VFP.
A string argument ends with two zero bytes, and a binary (`Q`) argument is passed as its bytes, so the Unicode
(`...W`) Windows functions work as in VFP: `STRCONV(x, 5)` returns the UTF-16 bytes of the text, one character per
byte, and `STRCONV(x, 6)` turns such bytes back into text.

#### Non-visual classes (Custom, ReportListener)

Classes based on `Custom` or `ReportListener` inherit `XSharp.VFP.Custom` (directly, or through
`XSharp.VFP.UI.ReportListener`), as in VFP:

- `Init`, `Destroy`, `Error` and, for a ReportListener, its events (`LoadReport`, `BeforeReport`, `BeforeBand`, `Render`,
  `EvaluateContents`, …) keep their VFP name and override the runtime's virtual methods; `DODEFAULT()` calls the parent's.
- The constructor of the runtime class calls `Init()` with the creation parameters, after the property defaults
  (assigned in `_InitProperties()`).
- `Destroy()` is not called when the last reference is released, as in VFP: .NET calls it later, from the garbage
  collector's finalizer thread. It is not called when the program ends, and an error in it is ignored. Code that must
  run at a given moment (closing a file, freeing a handle) should be called explicitly.

#### Array access
In X#, array elements are accessed using brackets [].  
In VFP, it is possible to use parenthesis ().  
But this can be a problem when accessing a .Net typed-array.   
So, in order to ease the port of VFP appls, some array access have been turned to method call in the XSharp.VFP.UI, the Control layer that ease access to .NET Controls with VFP syntax.  
~~~~
x = __screen.FormCount
__screen.Forms(x-1).Release() // Here, Forms array will be replaced by Forms Method call.
~~~~

#### Access Fields in the current Area/Cursor
In VFP, it is possible to reference the current WorkArea/Cursor using its name, and to point to specific fields by specifying their name after a Dot selector, like with :
~~~~
? movie.title
~~~~
Unfortunately, in X# the Dot selector is used for Objects, so you will have to use an arrow as selector, like with :
~~~~
? movie->title
~~~~

#### Undeclared Vars
You can use a undeclared var anywhere in your code.
This is something that X# will recognize and support.  
In such case, X# will create a MemVar: a local, untyped, var.

But, there are some cases, where this will not work. For eg:
~~~~
IF SQLExec(nHandle,"SELECT *  FROM employees ORDER BY id ASC  LIMIT 1","CurResult") <=0 THEN &&& validate error first. 
   Aerror(laErr)
   Messagebox("Check the following error: " + Chr(13) + laErr[2],'Alert',3000)
   RETURN .F.
ENDIF 
~~~~
In the previous code, the var **laErr** has never been declared at this level, but it is used as a **REF** var by the AError() function.   
This type of construction is **not** supported by X#.


#### Unsupported Functions
When building your VFP App, you may call some functions that are not supported by X#.  
The compiler will express a warning (**XS0618**), but will generate an Exe, that will certainly crash at Runtime.   

To avoid that, indicate these warnings as Errors.  
To do so, with MS Visual Studio, follow these indications :  
- Open the Properties of the Project
- Go To Build
- In section _Treat Warning as Errors_, enter the Specific Warning : XS0618  






