# fable-standalone

The Fable compiler, compiled to JavaScript. It compiles F# code in environments that have JavaScript but not .NET (browser, Node.js). The output is the source code of the target language.

## Package content

| Path | Content |
| --- | --- |
| `dist/bundle.min.js` | The compiler. It sets the global `__FABLE_STANDALONE__`. |
| `dist/worker.min.js` | A web worker for the compiler. It loads `bundle.min.js` from its own directory. |
| `dist/fable-library-js/` | The JavaScript runtime library that the compiled code imports. |
| `src/Interfaces.fs` | The F# types of the compiler API. |
| `src/Worker/Shared.fs` | The F# types of the worker messages. |

The package does not contain the .NET assemblies that the compiler reads. They are in `@fable-org/fable-metadata`.

## `fableVersion`

`package.json` has the version of Fable that the bundle was built from:

```json
{
    "version": "3.0.0",
    "fableVersion": "5.14.0"
}
```

`manager.Version` and the `Loaded` answer of the worker give the same version at run time.

## Compiler API

`__FABLE_STANDALONE__.init()` returns an `IFableManager`.

```fsharp
open Fable.Core
open Fable.Standalone

type IFableInit =
    abstract init: unit -> IFableManager

[<Global("__FABLE_STANDALONE__")>]
let FableInit: IFableInit = jsNative

type Writer() =
    let sb = System.Text.StringBuilder()

    interface IWriter with
        member _.Write(str) =
            async { sb.Append(str) |> ignore }

        member _.MakeImportPath(path) = path
        member _.AddSourceMapping(_) = ()
        member _.Dispose() = ()

    member _.Result = sb.ToString()

let compile (references: string[]) (readAllBytes: string -> byte[]) (source: string) =
    async {
        let manager = FableInit.init ()
        let checker = manager.CreateChecker(references, readAllBytes, [||])

        let results =
            manager.ParseAndCheckProject(checker, "project.fsproj", [| "Program.fs" |], [| source |])

        let result =
            manager.CompileToTargetAst("fable-library-js", results, "Program.fs", None, "javascript")

        let writer = new Writer()
        do! manager.PrintTargetAst(result, writer)
        return writer.Result, Array.append results.Errors result.FableErrors
    }
```

- `references` has the assembly names without `.dll`.
- `readAllBytes` gets an assembly name with `.dll` and returns the bytes of the assembly.
- The first argument of `CompileToTargetAst` is the directory that the output uses for the imports of the runtime library.
- The last argument of `CompileToTargetAst` is the target language, for example `javascript` or `python`. `getLanguage` in `src/Main.fs` has all the names.

## Worker

The worker receives and sends strings. Each string is a `WorkerRequest` or a `WorkerAnswer` of `src/Worker/Shared.fs`, encoded with `Thoth.Json` (`Encode.Auto.toString`). A union case is an array of the case name and the fields.

```js
worker.postMessage(JSON.stringify(["CreateChecker", "https://example.com/metadata", [], null, [], null]))
```

### `CreateChecker`

`CreateChecker` must be the first request. The worker ignores the requests that it receives before the first `CreateChecker`. After `Loaded`, it ignores `CreateChecker`.

| Field | Content |
| --- | --- |
| `refsDirUrl` | The URL of the directory that has the assemblies. |
| `extraRefs` | The names, without `.dll`, of the assemblies to load in addition to those of `Fable.Metadata.coreAssemblies`. |
| `refsExtraSuffix` | A suffix for the assembly URLs. The worker fetches `<refsDirUrl>/<name>.dll<refsExtraSuffix>`. |
| `otherFSharpOptions` | Options for the F# compiler. |
| `precompiledInfo` | The data of a precompiled library, or `null`. |

The worker answers `Loaded` with its Fable version, or `LoadFailed` with a message:

```json
["Loaded", "5.14.0"]
```

```json
["LoadFailed", "Cannot load FSharp.Core.dll from https://example.com/metadata/FSharp.Core.dll: 404 Not Found"]
```

The worker answers `LoadFailed` in these conditions:

- It cannot fetch an assembly. The message has the assembly name, the URL and the HTTP status or the network error.
- A response is not an assembly. The message has the assembly name and the URL.
- `precompiledInfo` is from a different Fable version. The message has the two versions.
- The request is an array that starts with `"CreateChecker"` and has incorrect fields. The message has the error of the decoder.

After `LoadFailed`, the worker accepts a new `CreateChecker`.

### Compilation

`CompileCode` compiles one file and answers `CompilationFinished`. `CompileFiles` compiles a project and answers `CompilationsFinished`. The two answer `CompilerCrashed` with a message when the compiler throws.

## Precompiled libraries

A precompiled library is the output of `fable precompile`. Only the Fable version that wrote a precompiled library can read it. Run `fable precompile` with the version in `fableVersion`.

With the compiler API:

- Add the name of the precompiled assembly to the `references` of `CreateChecker`.
- Pass an `IPrecompiledInfo` to `ParseAndCheckProject` or `ParseAndCheckFileInProject`. `CreateChecker` does not accept it.
- Compare the `CompilerVersion` of `precompiled_info.json` with `manager.Version`. The compiler API does not make this check.

With the worker:

- Add `Fable.Precompiled` to the `extraRefs` of `CreateChecker`.
- Pass a `PrecompiledInfo` in the `precompiledInfo` field of `CreateChecker`.
