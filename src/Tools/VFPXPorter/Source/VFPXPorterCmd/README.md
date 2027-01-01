# VFPXPorterCmd

Command-line interface for **VFPXPorter** — a tool that converts Visual FoxPro (VFP)
forms, class libraries, and full projects to X# / WinForms code.

The actual conversion engine lives in **VFPXPorterLib**. VFPXPorterCmd is a thin
wrapper around that library, intended for scripted and batch use. The same library
is also used by the GUI tool (**VFPXPorter**).

---

## Usage

```
VFPXPorterCmd -o:"<output>" [-f:"<file>" ...] [-p:"<project>"] [options]
```

Paths may be absolute or relative to the current directory. Wrap paths containing
spaces in double quotes: `-p:"C:\My App\myapp.pjx"`.

A log file is written automatically to `VFPXPorter.log` in the output folder.
Use `-l:"<path>"` to write it elsewhere instead.

### Input / output

| Argument | Description |
|----------|-------------|
| `-f:"<path>"` | SCX (form) or VCX (class library) to convert. Repeatable. |
| `-p:"<path>"` | PJX (VFP project) to convert entirely (forms, libraries, menus, programs). |
| `-o:"<path>"` | Output folder. **Created automatically** if it does not exist. |
| `-b` | Back up the source structure to XML files before converting. |
| `-l:"<path>"` | Write log to a specific file instead of the default location. |
| `-dataFolder:"<path>"` | Override the Data folder (templates, rules JSON files, etc.). |
| `-outputType:<type>` | Target project type: `WindowsExe` (default), `ClassLibrary`, or `Console`. |

### Project options

All boolean flags accept a `-no` prefix to invert them (e.g. `-noStoreInFolders`).

| Argument | Default | Description |
|----------|---------|-------------|
| `-keepFolderStructure` | **on** | Preserve the original VFP project folder structure. When off, falls back to `-storeInFolders`. |
| `-storeInFolders` | **on** | Organize output into Forms / Libs / Menus / Code subfolders (only used when `-noKeepFolderStructure` is set). |
| `-emptyFolder` | on | Empty the output folder before exporting. |
| `-libInSubFolder` | on | Place library files in a subfolder of the output. |
| `-separateLibraryProjects` | on | One `.xsproj` per class library (VCX), referenced by the main project. When off, all libraries go into a single `ClassLibraries.xsproj`. |
| `-addLibraryNamespace` | on | Add the library namespace to `VFPXPorter.xh`. |
| `-typedThisFormSet` | off | Type `ThisFormSet` with the exported FormSet class. |
| `-ignoreErrors` | on | Keep exporting after non-fatal errors. |
| `-folderNames:"<map>"` | `Forms=Forms;Libs=Libs;...` | Custom subfolder name mapping. |

### Project file options

Format of the generated `.xsproj` and solution files. An invalid value prints a warning and keeps the default.

| Argument | Default | Description |
|----------|---------|-------------|
| `-projectFormat:<format>` | `Classic` | `Classic` (MSBuild 2003 format) or `Sdk` (SDK-style `<Project Sdk="Microsoft.NET.Sdk">`). |
| `-targetFramework:"<tfm>"` | `net472` | SDK projects only. Target framework, written as-is (e.g. `net472`, `net48`, `net8.0-windows`). |
| `-frameworkVersion:"<x.y.z>"` | `4.7.2` | Classic projects only. `TargetFrameworkVersion` value. |
| `-xsharpReferences:<mode>` | `NuGet` | SDK projects only. `NuGet` (X# packages) or `InstalledAssemblies` (HintPath to the X# installation). |
| `-xsharpVersion:"<x.y.z>"` | *(installed X#)* | SDK projects only. Version of the X# packages. By default, the version of the installed X# (highest `XSharp.VFP` package in `<X# folder>\Nuget`); `*` if X# is not found. |
| `-solutionFormat:<format>` | `Sln` | `Sln` or `Slnx` (XML solution, Visual Studio 2022 17.13 and later). Works with both project formats. When appending to an existing `.slnx`, its other projects keep their type and solution folder. |
| `-platform:<platform>` | `x86` | `x86` or `AnyCPU`: the `PlatformTarget` of every exported project (classic, SDK and XIDE). VFP programs are 32-bit: VFP code that reads memory with 4-byte addresses or fixed structure offsets (`SYS(2600)`, structures passed to `DECLARE ... IN` functions, e.g. `_gdiplus`), or loads a 32-bit DLL, only works in a 32-bit process. An `AnyCPU` program runs as 64-bit on 64-bit Windows. |

> SDK projects reference the single `XSharp.VFP` package (it contains `XSharp.VFP.UI` and brings
> `XSharp.RT` / `XSharp.Core` as dependencies). `InstalledAssemblies` only works for .NET Framework
> targets: the X# installation has no .NET 8 runtime assemblies, so the package is used instead.
> Building an exported SDK project requires X# to be installed (it provides the compiler).

### Code conversion options

| Argument | Default | Description |
|----------|---------|-------------|
| `-keepOriginal` | on | Keep original VFP code as comments in the output. |
| `-convertThisObject` | on | Convert `This` / `ThisForm` references. |
| `-convertStatement` | on | Convert VFP statements to method calls. |
| `-convertStatementOnlyIfLast` | **on** | Only convert a statement if it is the last token on the line. |
| `-prefixClassFile` | **off** | Prefix output file names with the form / library name. |
| `-prefixEvent` | **on** | Prefix event methods with the form name. |
| `-keepFoxProEventName` | on | Keep the FoxPro event name in generated event handlers. |
| `-generateOnlyHandledEvent` | **on** | Only emit event handlers listed in `EventRules.json`. |
| `-removeSet` | on | Remove the `Set_` prefix from event handler names. |
| `-expandWithEndWith` | off | Expand `WITH ... ENDWITH` blocks (fix for nested `WITH`). |
| `-expandElif` | **on** | Rewrite `#ELIF` (not supported by X#) as `#ELSE` followed by a nested `#IF`, with one more `#ENDIF` at the end of the block. |
| `-disableFunctionIf` | **on** | A `#IF` whose condition calls a function (VFP evaluates it when compiling, for example `#IF "4" $ OS()`; X# cannot) becomes `#IF .F.`, with the original condition in a comment. |
| `-expandAbbreviations` | **on** | A call to an abbreviated VFP function name (4 letters or more: `TRANS()`, `ALLTR()`, `EVAL()`) becomes the full name (`TRANSFORM()`, `ALLTRIM()`, `EVALUATE()`) when only one VFP function starts with it. |
| `-hoistLocals` | **on** | VFP `LOCAL`s belong to the whole procedure, X# `LOCAL`s to their block: a `LOCAL` written in a block (`IF`, `FOR`, `DO WHILE`...) is declared at the start of the procedure, and a name a `LOCAL` repeats is removed from it. Arrays stay where they are. |
| `-prefixTypeNameFields` | **on** | A field whose name is also the name of a type X# can see (`Type`, `Double`, `Label`, `File`...) is read as the type by X#: `LOCATE FOR Type = 1` does not compile (XS0119). In the `FOR` / `WHILE` clauses of commands, such a name used as a value becomes `_FIELD->Type`. The names are listed in `Data\FieldTypeNames.json`. |
| `-foxArraySupport` | **on** | The exported projects are compiled with `/fox2` (FoxPro compatible arrays, `<Fox2>true</Fox2>` in the `.xsproj`): assigning a value to an array fills every element (`laTotals = 0`), as in VFP, instead of replacing the array; `Name(1,2)` can be an array element. Adds some code at run time. XIDE files get `FOX2 = 1`. |
| `-nameUDF` | off | Use the XPorter-built name for user-defined methods. |
| `-modifier:<mod>` | `PUBLIC` | Access modifier for generated fields: `PUBLIC`, `PROTECTED`, or `PRIVATE`. |
| `-classNamePrefix:<prefix>` | *(empty)* | Prefix added to every exported class name, to avoid collisions between VFP class names and cursor aliases (e.g. `Vfp_Customers`). |

Exit codes: `0` = success, `1` = error.

### Examples

Convert a full VFP project:
```
VFPXPorterCmd -p:"C:\MyApp\myapp.pjx" -o:"C:\Output"
```

Convert a full project with backup and a custom log:
```
VFPXPorterCmd -p:"C:\MyApp\myapp.pjx" -o:"C:\Output" -b -l:"C:\Logs\export.log"
```

Convert a single form:
```
VFPXPorterCmd -f:"C:\MyApp\myform.scx" -o:"C:\Output"
```

Convert several standalone files in one run:
```
VFPXPorterCmd -f:"forms\customer.scx" -f:"libs\common.vcx" -o:"C:\Output"
```

Convert a full project to SDK-style projects for .NET 8, with an `.slnx` solution:
```
VFPXPorterCmd -p:"C:\MyApp\myapp.pjx" -o:"C:\Output" -projectFormat:Sdk -targetFramework:"net8.0-windows" -solutionFormat:Slnx
```

---

## What is generated

### From a single SCX / VCX file (`-f`)

| File | Content |
|------|---------|
| `<FormName>.prg` | Form class — constructor, event handlers, user-defined methods |
| `<FormName>.designer.prg` | Designer class — control declarations and InitComponent() |
| `Backup\` *(with `-b`)* | XML snapshot of the SCX/VCX internal structure |

### From a PJX project file (`-p`)

Everything above, for each form and class library in the project, plus:

| File | Content |
|------|---------|
| `<ProjectName>.xsproj` | X# project file referencing all generated sources |
| `<ProjectName>.sln` | Visual Studio solution |
| `VFPStart.prg` | Application entry point (`Main`) |
| `VFPXPorter.xh` | Header file with support-library imports |
| Menu files *(if any)* | X# menu classes |

The CLI always writes the `.xsproj` and the `.sln` directly into the `-o` folder
(the GUI's "place solution and project in the same directory" split is not yet
exposed here — see *Planned / Not yet implemented*).

---

## Deployment requirements

VFPXPorterCmd needs the following alongside the executable:

```
VFPXPorterCmd.exe
VFPXPorterLib.dll
Data\
  PropRules.json
  EventRules.json
  TypeConvert.json
  Statements.json
  VFP2WinForms.json
  ColorProperties.json
  AliasTypeCollisions.json
  Templates\
    Designer\   (prefix.prg, starttype.prg, inittype.prg, endtype.prg)
    Form\       (prefix.prg, starttype.prg, inittype.prg, endtype.prg)
    SingleFile\ (prefix*.prg, starttype*.prg, inittype*.prg, endtype*.prg)
    Tools\      (VFPXPorter.xh, VFPCmd.xh, Helpers.prg, XSharp.VFP.UI.dll)
    Others\     (VFPStart.prg)
    Menu\       (MenuContainer.prg)
```

---

## Current state

| Feature | Status | Notes |
|---------|--------|-------|
| SCX form export | Working | Single file via `-f` |
| VCX library export | Working | Single file via `-f` |
| PJX project export | Working | Full project via `-p` |
| Menu (MNX) export | Working | Via project export only |
| Report (FRX) export | Not implemented | Planned |
| Backup to XML | Working | `-b` flag |
| File logging | Working | Auto `VFPXPorter.log` or `-l` flag |
| Exit codes | Working | 0 = OK, 1 = error |
| Auto-create output folder | Working | |
| Batch (multiple `-f`) | Working | Repeat `-f` as needed |
| Settings overrides | Working | All `XPorterSettings` fields exposed as switches |

---

## Planned / Not yet implemented

- **Report (FRX) export** — conversion of VFP reports to a .NET reporting format.
- **Config file** — load settings from a JSON file per project instead of
  specifying them on every command line.
- **Solution/project folder split** — the GUI's "place solution and project in the
  same directory" option (main/solution folder vs. a project subfolder named after
  the project) has no CLI equivalent yet; `-o` is always used for both.
