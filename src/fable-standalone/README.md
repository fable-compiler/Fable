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
        let checker = manager.CreateChecker(references, readAllBytes, [||], "javascript")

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
- The last argument of `CreateChecker` and of `CompileToTargetAst` is the target language, for example `javascript` or `python`. The two must be the same. `getLanguage` in `src/Main.fs` has all the names.

## Worker

The worker receives and sends strings. Each string is the JSON of an array with two items: the name of the message and an object with the fields.

```js
worker.postMessage(JSON.stringify(["CreateChecker", { RefsDirUrl: "https://example.com/metadata", Language: "javascript", OtherFSharpOptions: [] }]))
worker.postMessage(JSON.stringify(["CompileFiles", { Files: [{ Name: "Program.fs", Content: "module Program" }] }]))

worker.addEventListener("message", (event) => {
    const [name, fields] = JSON.parse(event.data)
    if (name === "CompilationsFinished") console.log(fields.Code[0])
})
```

- An optional field can be absent or `null`.
- The worker ignores the keys that it does not know.
- `Id` is a GUID string, for example `"00000000-0000-0000-0000-000000000001"`. The answer has the `Id` of its request.
- `Line` is 1-based and `Column` is 0-based. `LineText` is the full text of the line.
- `Language` is the target language, for example `javascript` or `python`. `getLanguage` in `src/Main.fs` has all the names.
- A file is an object with `Name` and `Content`.

The F# types are `WorkerRequest` and `WorkerAnswer` in `src/Worker/Shared.fs`. An F# client encodes and decodes them with `Thoth.Json` (`Encode.Auto.toString`, `WorkerRequest.Decoder`, `WorkerAnswer.Decoder`).

### Requests

| Request | Required fields | Optional fields | Answer |
| --- | --- | --- | --- |
| `CreateChecker` | `RefsDirUrl`, `Language`, `OtherFSharpOptions` | `ExtraRefs`, `RefsExtraSuffix`, `PrecompiledInfo` | `Loaded` or `LoadFailed` |
| `ChangeOptions` | `Language`, `OtherFSharpOptions` | | None |
| `ParseCode` | `Code` | | `ParsedCode` |
| `ParseFile` | `File`, `Files` | | `ParsedCode` |
| `CompileCode` | `Code` | | `CompilationFinished` |
| `CompileFiles` | `Files` | `FilesToEmit` | `CompilationsFinished` |
| `Tokenize` | `Id`, `Source` | `Defines` | `Tokenized` |
| `GetSemanticClassification` | `Id` | `File` | `FoundSemanticClassification` |
| `GetTooltip` | `Id`, `Line`, `Column`, `LineText` | `File` | `FoundTooltip` |
| `GetCompletions` | `Id`, `Line`, `Column`, `LineText` | `File` | `FoundCompletions` |
| `GetCompletionDescription` | `Id`, `Index` | | `FoundCompletionDescription` |
| `GetDeclarationLocation` | `Id`, `Line`, `Column`, `LineText` | `File` | `FoundDeclarationLocation` |
| `GetSymbolUses` | `Id`, `Line`, `Column`, `LineText` | `File` | `FoundSymbolUses` |

After `Loaded`, a request that fails gets the answer `CompilerCrashed`. A request that the worker cannot decode gets no answer. The worker writes the error of the decoder to the console.

| Field | Type | Content |
| --- | --- | --- |
| `RefsDirUrl` | string | The URL of the directory that has the assemblies. |
| `ExtraRefs` | string[] | The names, without `.dll`, of the assemblies to load in addition to those of `Fable.Metadata.coreAssemblies`. Default: none. |
| `RefsExtraSuffix` | string | A suffix for the assembly URLs. The worker fetches `<RefsDirUrl>/<name>.dll<RefsExtraSuffix>`. Default: no suffix. |
| `OtherFSharpOptions` | string[] | Options for the F# compiler, and the Fable options `--typedArrays` and `--sourceMaps`. An empty array means no options. |
| `PrecompiledInfo` | object | The data of a precompiled library. Default: no precompiled library. |
| `Code` | string | The F# source of one file. The name of the file is `test.fs`. |
| `Files` | file[] | The files of the project, in the order of compilation. |
| `File` of `ParseFile` | string | The `Name` of the file to check. |
| `File` of the other requests | string | The `File` of a `ParseFile` request. Default: the file of `ParseCode`. |
| `FilesToEmit` | string[] | The `Name` of each file to compile. The worker checks all the files. Default: all the files. An empty array also means all the files. |
| `Source` | string | The F# source to tokenize. |
| `Defines` | string[] | The symbols that are defined for `#if`. Default: none. |
| `Index` | integer | The index of an item in the `Items` of the last `FoundCompletions` answer. |

### Answers

| Answer | Fields |
| --- | --- |
| `Loaded` | `Version` |
| `LoadFailed` | `Message` |
| `ParsedCode` | `Errors` |
| `CompilationFinished` | `Code`, `Language`, `Errors`, `Stats` |
| `CompilationsFinished` | `Code`, `Language`, `Errors`, `Stats` |
| `CompilerCrashed` | `Message` |
| `Tokenized` | `Id`, `Lines` |
| `FoundSemanticClassification` | `Id`, `Items` |
| `FoundTooltip` | `Id`, `Tooltips` |
| `FoundCompletions` | `Id`, `Items` |
| `FoundCompletionDescription` | `Id`, `Tooltips` |
| `FoundDeclarationLocation` | `Id`, `Location` |
| `FoundSymbolUses` | `Id`, `Uses` |

The types of `Fable.Standalone` are in `src/Interfaces.fs`.

| Field | Type | Content |
| --- | --- | --- |
| `Version` | string | The version of Fable. |
| `Message` | string | The error message. |
| `Errors` | `Fable.Standalone.Error[]` | The errors and the warnings. |
| `Code` of `CompilationFinished` | string | The output. It is empty if there is an error. |
| `Code` of `CompilationsFinished` | string[] | The output of each file of `FilesToEmit`, in the same order. It is an empty array if there is an error. |
| `Language` | string | The `Language` of the last `CreateChecker` or `ChangeOptions` request. |
| `Stats` | object | The durations in milliseconds: `FCS_checker`, `FCS_parsing`, `Fable_transform`. |
| `Lines` | `Fable.Standalone.Token[][]` | The tokens of each line of `Source`. |
| `Items` of `FoundSemanticClassification` | `Fable.Standalone.SemanticClassification[]` | The classified ranges of the file. |
| `Items` of `FoundCompletions` | `Fable.Standalone.Completion[]` | The completions. |
| `Tooltips` | `Fable.Standalone.ToolTip[]` | The tooltips. |
| `Location` | `Fable.Standalone.DeclarationLocation` | A union case: an array of the case name and the fields. |
| `Uses` | `Fable.Standalone.SymbolUse[]` | The uses of the symbol in the file. |

`FoundSemanticClassification`, `FoundTooltip`, `FoundCompletions` and `FoundSymbolUses` have an empty array if the file is not parsed. `FoundDeclarationLocation` has `["NotFound", "file not parsed"]`.

### `CreateChecker`

`CreateChecker` must be the first request. The worker ignores the requests that it receives before the first `CreateChecker`. After `Loaded`, it ignores `CreateChecker`.

```json
["Loaded", { "Version": "5.14.0" }]
```

```json
["LoadFailed", { "Message": "Cannot load FSharp.Core.dll from https://example.com/metadata/FSharp.Core.dll: 404 Not Found" }]
```

The worker answers `LoadFailed` in these conditions:

- It cannot fetch an assembly. The message has the assembly name, the URL and the HTTP status or the network error.
- A response is not an assembly. The message has the assembly name and the URL.
- `PrecompiledInfo` is from a different Fable version. The message has the two versions.
- The language is not supported.
- The request is an array that starts with `"CreateChecker"` and has incorrect fields. The message has the error of the decoder.

After `LoadFailed`, the worker accepts a new `CreateChecker`.

### `ChangeOptions`

`ChangeOptions` sets the `Language` and the `OtherFSharpOptions` of the next requests. It replaces the values of `CreateChecker`.

```js
worker.postMessage(JSON.stringify(["ChangeOptions", { Language: "python", OtherFSharpOptions: ["--define:MY_DEFINE"] }]))
```

The worker does not answer. If the language is not supported, it answers `CompilerCrashed` and keeps the previous values.

### `PrecompiledInfo`

| Field | Type | Content |
| --- | --- | --- |
| `CompilerVersion` | string | The `CompilerVersion` of `precompiled_info.json`. |
| `Files` | object[] | One object for each file of `precompiled_info.json`: `Path`, `RootModule` and the optional `OutPath`. |
| `InlineExprHeaders` | string[] | The `InlineExprHeaders` of `precompiled_info.json`. |
| `InlineExprChunks` | string[] | The content of each `inline_exprs_<index>.browser.json`, in the same order. |

## Precompiled libraries

A precompiled library is the output of `fable precompile`. Only the Fable version that wrote a precompiled library can read it. Run `fable precompile` with the version in `fableVersion`.

With the compiler API:

- Add the name of the precompiled assembly to the `references` of `CreateChecker`.
- Pass an `IPrecompiledInfo` to `ParseAndCheckProject` or `ParseAndCheckFileInProject`. `CreateChecker` does not accept it.
- Compare the `CompilerVersion` of `precompiled_info.json` with `manager.Version`. The compiler API does not make this check.

With the worker:

- Add `Fable.Precompiled` to the `ExtraRefs` of `CreateChecker`.
- Pass the `PrecompiledInfo` field in `CreateChecker`.
