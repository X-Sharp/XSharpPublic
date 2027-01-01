# Macro compiler example

Build `MacroCompiler.Example.xsproj` and run `MacroCompilerExample.exe` from
`Artifacts/MacroCompilerExample/<configuration>/<framework>/`.

Keep the example separate from the runtime test assemblies. The xUnit adapter
scans nearby DLLs for reporters. Loading this example makes its custom
`AllTrim()` visible to macro expressions in unrelated tests.

## Upgrading an existing checkout

Before running runtime tests, remove any old `MacroCompilerTest.dll`,
`MacroCompilerTest.exe`, `MacroCompilerTest.exe.config`, `MacroCompilerTest.pdb`,
`MacroCompilerTest.deps.json` and `MacroCompilerTest.runtimeconfig.json` files
from the framework folders under `Artifacts/Debug/` and `Artifacts/Release/`.
Rebuilding the renamed project can leave those files behind.
